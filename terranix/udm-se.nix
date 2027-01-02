{
  desired,
  inventory,
  lib,
  statePath ? "/var/lib/udm-se/terraform.tfstate",
  ...
}:

let
  asConfig = value: if builtins.isString value || builtins.isPath value then import value else value;
  desiredConfig = asConfig desired;
  inventoryConfig = asConfig inventory;
  hosts = inventoryConfig.hosts;
  normalizeMac = mac: lib.toLower mac;
  normalizeHostname =
    hostname:
    let
      dropDashes =
        remaining:
        if remaining == [ ] || builtins.head remaining != "-" then
          remaining
        else
          dropDashes (builtins.tail remaining);
      collapse =
        remaining:
        if remaining == [ ] then
          [ ]
        else
          let
            char = builtins.head remaining;
            rest = builtins.tail remaining;
          in
          [ char ] ++ collapse (if char == "-" then dropDashes rest else rest);
    in
    builtins.concatStringsSep "" (collapse (lib.stringToCharacters hostname));
  macHex = mac: lib.replaceStrings [ ":" "-" ] [ "" "" ] (normalizeMac mac);
  networkIds = (desiredConfig.locals or { }).udm_se_network_ids or { };
  wlanFilters = (desiredConfig.locals or { }).udm_se_wlan_filters or { };
  hostMacs = map (host: normalizeMac host.mac) hosts;
  desiredResources = desiredConfig.resource or { };
  # Client/WLAN-only desired modules have no firewall baseline to isolate.
  isolationEnabled = desiredResources ? unifi_firewall_policy;
  desiredClients = desiredResources.unifi_client or { };
  desiredClientByMac = lib.listToAttrs (
    map (value: {
      name = normalizeMac (value.mac or "");
      value = value;
    }) (lib.attrValues desiredClients)
  );
  clientLifecycle = {
    ignore_changes = [ "skip_forget_on_destroy" ];
    prevent_destroy = true;
  };
  retainClient = name: value: !(builtins.elem (normalizeMac (value.mac or "")) hostMacs);
  retainedClients = lib.mapAttrs (name: value: value // { lifecycle = clientLifecycle; }) (
    lib.filterAttrs retainClient desiredClients
  );
  networkIdFor =
    host:
    let
      id = networkIds.${normalizeMac host.mac} or null;
    in
    if id == null then
      throw "No exported non-WAN network contains the inventory IP for ${host.mac}"
    else
      id;
  generatedClients = lib.listToAttrs (
    map (host:
      let
        mac = normalizeMac host.mac;
        existing = desiredClientByMac.${mac} or {};
        fixedIpUnchanged = existing ? fixed_ip && existing.fixed_ip == host.ip;
        networkConfig =
          if fixedIpUnchanged then
            if existing ? fixed_ip_network_id then
              { fixed_ip_network_id = existing.fixed_ip_network_id; }
            else
              { }
          else
            { fixed_ip_network_id = networkIdFor host; };
      in
      {
        name = "inventory_${macHex host.mac}";
        value = (existing // {
          mac = mac;
          name = host.name;
          fixed_ip = host.ip;
          local_dns_record = normalizeHostname host.hostname;
          allow_existing = true;
          skip_forget_on_destroy = true;
          site = "default";
          lifecycle = clientLifecycle;
        }) // networkConfig;
      }
    ) hosts
  );
  allClients = retainedClients // generatedClients;
  clientNames = inventoryConfig.clientNames or [ ];
  iotNames = inventoryConfig.iotNames or [ ];
  vpnClientNames = inventoryConfig.vpnClientNames or [ ];
  nameMetadataValid =
    !isolationEnabled ||
    (builtins.isList clientNames &&
      builtins.isList iotNames &&
      builtins.isList vpnClientNames &&
      lib.all builtins.isString clientNames &&
      lib.all builtins.isString iotNames &&
      lib.all builtins.isString vpnClientNames &&
      clientNames != [ ] &&
      iotNames != [ ] &&
      builtins.length vpnClientNames == 2);
  nameMetadataError = "Encrypted inventory must define non-empty clientNames and iotNames plus exactly two vpnClientNames when isolation is enabled";
  ensure = condition: message: value: if condition then value else throw message;
  ipv4Octet = "(25[0-5]|2[0-4][0-9]|1[0-9]{2}|[1-9]?[0-9])";
  isIpv4 = value:
    builtins.isString value && builtins.match "${ipv4Octet}(\\.${ipv4Octet}){3}" value != null;
  resolveRecord =
    kind: name:
    let
      matches = lib.filter (value: (value.name or "") == name) (lib.attrValues allClients);
    in
    if builtins.length matches != 1 then
      throw "Expected exactly one ${kind} record named ${name}; found ${toString (builtins.length matches)}"
    else
      let
        value = builtins.head matches;
      in
      if kind == "client" && (value.fixed_ip or "") == "" then
        throw "Selected Client ${name} has an empty fixed_ip"
      else
        value;
  selectedClients =
    if isolationEnabled then
      ensure nameMetadataValid nameMetadataError (map (name: resolveRecord "client" name) clientNames)
    else [ ];
  selectedIot =
    if isolationEnabled then
      ensure nameMetadataValid nameMetadataError (map (name: resolveRecord "iot" name) iotNames)
    else [ ];
  validateClient =
    value:
    let ip = value.fixed_ip or "";
    in
    if !isIpv4 ip then throw "Selected Client ${value.name or ""} has an invalid fixed_ip" else value;
  validatedClients = map validateClient selectedClients;
  clientFixedIpsRaw = map (value: value.fixed_ip) validatedClients;
  ensureUnique =
    label: values:
    ensure
      (builtins.length values == builtins.length (lib.unique values))
      "${label} fixed IPs must be unique"
      values;
  clientFixedIps = ensureUnique "selected Client" clientFixedIpsRaw;
  vpnClientRecords = lib.filter (value: builtins.elem (value.name or "") vpnClientNames) validatedClients;
  vpnClientIps =
    if isolationEnabled then
      ensure
        (builtins.length vpnClientRecords == 2 && !(lib.any (value: value.blocked or false) vpnClientRecords))
        "The two VPN clients must be present and unblocked; blocked VPN clients require separate reconciliation"
        [ "192.168.3.2" "192.168.3.3" ]
    else
      [ "192.168.3.2" "192.168.3.3" ];
  clientIps = clientFixedIps ++ vpnClientIps;
  clientAllowIps =
    map (value: value.fixed_ip) (lib.filter (value: !(value.blocked or false)) validatedClients)
    ++ vpnClientIps;
  validateIot =
    value:
    let ip = value.fixed_ip or "";
    in
    if ip != "" && !isIpv4 ip then throw "Selected IoT ${value.name or ""} has an invalid fixed_ip" else value;
  validatedIot = map validateIot selectedIot;
  iotFixedIpsRaw = map (value: value.fixed_ip) (lib.filter (value: (value.fixed_ip or "") != "") validatedIot);
  iotIps =
    if isolationEnabled then
      ensure (iotFixedIpsRaw != [ ]) "IoT group has no fixed IPs" (ensureUnique "selected IoT" iotFixedIpsRaw)
    else
      [ ];
  dynamicIotMacs = lib.unique (
    map (value: normalizeMac value.mac) (
      lib.filter (value: (value.fixed_ip or "") == "" && !(value.blocked or false)) validatedIot
    )
  );
  blockedMacs = lib.unique (
    map (value: normalizeMac value.mac) (lib.filter (value: value.blocked or false) (lib.attrValues allClients))
  );
  piholeIps = [ "10.0.0.53" "10.0.0.54" ];
  homeAssistantIp = "10.0.0.55";
  reolinkIp = "10.0.0.44";
  armourIp = "10.0.10.2";
  toptonIp = "10.102.0.37";
  iotAllowedDestinations = lib.unique (piholeIps ++ [ homeAssistantIp ]);
  clientAllowedDestinations = lib.unique (iotIps ++ piholeIps ++ [ homeAssistantIp reolinkIp ]);
  haAllowedDestinations = lib.unique (iotIps ++ piholeIps ++ [ reolinkIp ]);
  internalAllowedSources = lib.unique (clientIps ++ iotIps ++ piholeIps ++ [ homeAssistantIp ]);
  zoneAttributes = {
    Internal = "internal";
    Vpn = "vpn";
    Gateway = "gateway";
    NAS = "nas";
  };
  zoneRef = name: lib.tf.ref "data.unifi_firewall_zone.${zoneAttributes.${name}}.id";
  endpoint =
    {
      zone,
      target,
      ips ? null,
      ipGroupId ? "",
      clientMacs ? null,
      networkIds ? null,
      port ? "",
      portMatchingType ? "ANY",
      matchOppositeIps ? false,
    }:
    {
      zone_id = zoneRef zone;
      matching_target = target;
      iid = "";
      ip_group_id = ipGroupId;
      mac = "";
      match_mac = false;
      match_opposite_iid = false;
      match_opposite_ips = matchOppositeIps;
      match_opposite_networks = false;
      match_opposite_ports = false;
      port_group_id = "";
      port_matching_type = portMatchingType;
    }
    // lib.optionalAttrs (ips != null) { ips = ips; }
    // lib.optionalAttrs (clientMacs != null) { client_macs = clientMacs; }
    // lib.optionalAttrs (networkIds != null) { network_ids = networkIds; }
    // lib.optionalAttrs (port != "") { port = port; };
  anyEndpoint = zone: endpoint { inherit zone; target = "ANY"; };
  ipEndpoint = zone: ips: endpoint { inherit zone ips; target = "IP"; };
  oppositeIpEndpoint = zone: ips: (ipEndpoint zone ips) // { match_opposite_ips = true; };
  clientEndpoint = zone: macs: endpoint { inherit zone; target = "CLIENT"; clientMacs = macs; };
  groupEndpoint = zone: group:
    endpoint {
      inherit zone;
      target = "IP";
      ipGroupId = lib.tf.ref "unifi_firewall_group.${group}.id";
      ips = [ ];
    };
  allowPolicy =
    { name, source, destination, protocol ? "all", dependsOn ? [ ] }:
    {
      inherit name source destination;
      action = "ALLOW";
      site = "default";
      enabled = true;
      logging = true;
      protocol = protocol;
      ip_version = "IPV4";
      connection_state_type = "ALL";
      connection_states = [ ];
      create_allow_respond = true;
      description = "";
      match_opposite_protocol = false;
      depends_on = dependsOn;
      lifecycle.ignore_changes = [
        "icmp"
        "schedule"
        "source"
        "destination"
      ];
    };
  blockPolicy =
    { name, source, destination, dependsOn ? [ ] }:
    {
      inherit name source destination;
      action = "BLOCK";
      site = "default";
      enabled = true;
      logging = true;
      protocol = "all";
      ip_version = "IPV4";
      connection_state_type = "CUSTOM";
      connection_states = [ "NEW" ];
      create_allow_respond = false;
      description = "";
      match_opposite_protocol = false;
      depends_on = dependsOn;
      lifecycle.ignore_changes = [
        "icmp"
        "schedule"
        "source"
        "destination"
      ];
    };
  addresses = suffixes: map (suffix: "unifi_firewall_policy.${suffix}") suffixes;
  # Destination CLIENT and VPN-zone CLIENT BLOCKs are unsupported by the
  # controller. The two VPN clients are required to be unblocked above.
  blockedBlockResources =
    if !isolationEnabled || blockedMacs == [ ] then
      { }
    else
      {
        isolation_block_blocked_sources = blockPolicy {
          name = "Isolation: block blocked clients (source)";
          source = clientEndpoint "Internal" blockedMacs;
          destination = anyEndpoint "Internal";
        };
        isolation_block_internal_nas_blocked_sources = blockPolicy {
          name = "Isolation: block blocked clients (Internal to NAS)";
          source = clientEndpoint "Internal" blockedMacs;
          destination = anyEndpoint "NAS";
        };
      };
  phase1BlockedDependencies = addresses (lib.attrNames blockedBlockResources);
  dynamicAllowResources =
    if !isolationEnabled || dynamicIotMacs == [ ] then
      { }
    else
      {
        isolation_allow_ha_to_dynamic_iot = allowPolicy {
          name = "Isolation: HA to dynamic IoT";
          source = ipEndpoint "Internal" [ homeAssistantIp ];
          destination = clientEndpoint "Internal" dynamicIotMacs;
          dependsOn = phase1BlockedDependencies;
        };
        isolation_allow_clients_to_dynamic_iot_internal = allowPolicy {
          name = "Isolation: Clients to dynamic IoT (Internal)";
          source = ipEndpoint "Internal" clientAllowIps;
          destination = clientEndpoint "Internal" dynamicIotMacs;
          dependsOn = phase1BlockedDependencies;
        };
        isolation_allow_clients_to_dynamic_iot_vpn = allowPolicy {
          name = "Isolation: VPN to dynamic IoT";
          source = ipEndpoint "Vpn" clientAllowIps;
          destination = clientEndpoint "Internal" dynamicIotMacs;
          dependsOn = phase1BlockedDependencies;
        };
        isolation_allow_dynamic_iot_to_ha = allowPolicy {
          name = "Isolation: dynamic IoT to HA";
          source = clientEndpoint "Internal" dynamicIotMacs;
          destination = ipEndpoint "Internal" [ homeAssistantIp ];
          dependsOn = phase1BlockedDependencies;
        };
      };
  phase1AllowResources =
    if isolationEnabled then
      ({
      isolation_allow_nas_to_piholes = allowPolicy {
        name = "Isolation: NAS to piholes";
        source = anyEndpoint "NAS";
        destination = ipEndpoint "Internal" piholeIps;
        dependsOn = phase1BlockedDependencies;
      };
      isolation_allow_gateway_to_piholes = allowPolicy {
        name = "Isolation: Gateway to piholes";
        source = anyEndpoint "Gateway";
        destination = ipEndpoint "Internal" piholeIps;
        dependsOn = phase1BlockedDependencies;
      };
      isolation_allow_clients_to_topton = allowPolicy {
        name = "Isolation: Clients to Topton";
        source = ipEndpoint "Internal" clientAllowIps;
        destination = ipEndpoint "NAS" [ toptonIp ];
        dependsOn = phase1BlockedDependencies;
      };
      isolation_allow_vpn_to_topton = allowPolicy {
        name = "Isolation: VPN to Topton";
        source = ipEndpoint "Vpn" clientAllowIps;
        destination = ipEndpoint "NAS" [ toptonIp ];
        dependsOn = phase1BlockedDependencies;
      };
      isolation_allow_topton_to_ha = allowPolicy {
        name = "Isolation: Topton to HA";
        source = ipEndpoint "NAS" [ toptonIp ];
        destination = (ipEndpoint "Internal" [ homeAssistantIp ]) // {
          port = "8123";
          port_matching_type = "SPECIFIC";
        };
        protocol = "tcp";
        dependsOn = phase1BlockedDependencies;
      };
      }
      // dynamicAllowResources)
    else
      { };
  phase2Dependencies = addresses (lib.attrNames blockedBlockResources ++ lib.attrNames phase1AllowResources);
  phase2BlockResources =
    if isolationEnabled then
      ({
    isolation_block_iot_except_ha_piholes = blockPolicy {
      name = "Isolation: IoT to non-HA/piholes";
      source = groupEndpoint "Internal" "iot";
      destination = oppositeIpEndpoint "Internal" iotAllowedDestinations;
      dependsOn = phase2Dependencies;
    };
    isolation_block_clients_except_iot_ha_piholes = blockPolicy {
      name = "Isolation: Clients to non-IoT/HA/piholes";
      source = groupEndpoint "Internal" "clients";
      destination = oppositeIpEndpoint "Internal" clientAllowedDestinations;
      dependsOn = phase2Dependencies;
    };
    isolation_block_reolink_except_armour_ha = blockPolicy {
      name = "Isolation: Reolink only from Armour/HA";
      source = oppositeIpEndpoint "Internal" [ armourIp homeAssistantIp ];
      destination = ipEndpoint "Internal" [ reolinkIp ];
      dependsOn = phase2Dependencies;
    };
    isolation_block_ha_except_iot_piholes_reolink = blockPolicy {
      name = "Isolation: HA to non-IoT/piholes/Reolink";
      source = ipEndpoint "Internal" [ homeAssistantIp ];
      destination = oppositeIpEndpoint "Internal" haAllowedDestinations;
      dependsOn = phase2Dependencies;
    };
    isolation_block_piholes_except_piholes = blockPolicy {
      name = "Isolation: piholes to non-piholes";
      source = ipEndpoint "Internal" piholeIps;
      destination = oppositeIpEndpoint "Internal" piholeIps;
      dependsOn = phase2Dependencies;
    };
    isolation_block_unclassified_except_piholes = blockPolicy {
      name = "Isolation: unclassified hosts to non-piholes";
      source = oppositeIpEndpoint "Internal" internalAllowedSources;
      destination = oppositeIpEndpoint "Internal" piholeIps;
      dependsOn = phase2Dependencies;
    };
    isolation_block_vpn_except_clients_destinations = blockPolicy {
      name = "Isolation: VPN to non-IoT/HA/piholes";
      source = groupEndpoint "Vpn" "clients";
      destination = oppositeIpEndpoint "Internal" clientAllowedDestinations;
      dependsOn = phase2Dependencies;
    };
    isolation_block_vpn_to_reolink = blockPolicy {
      name = "Isolation: VPN to Reolink";
      source = groupEndpoint "Vpn" "clients";
      destination = ipEndpoint "Internal" [ reolinkIp ];
      dependsOn = phase2Dependencies;
    };
    isolation_block_internal_to_vpn = blockPolicy {
      name = "Isolation: Internal to VPN new connections";
      source = anyEndpoint "Internal";
      destination = anyEndpoint "Vpn";
      dependsOn = phase2Dependencies;
    };
    isolation_block_vpn_to_vpn = blockPolicy {
      name = "Isolation: VPN to VPN new connections";
      source = anyEndpoint "Vpn";
      destination = anyEndpoint "Vpn";
      dependsOn = phase2Dependencies;
    };
    isolation_block_gateway_to_reolink = blockPolicy {
      name = "Isolation: Gateway to Reolink";
      source = anyEndpoint "Gateway";
      destination = ipEndpoint "Internal" [ reolinkIp ];
      dependsOn = phase2Dependencies;
    };
      })
    else
      { };
  isolationPolicies = blockedBlockResources // phase1AllowResources // phase2BlockResources;
  isolationGroups = {
    clients = {
      name = "Clients";
      site = "default";
      type = "address-group";
      members = clientIps;
    };
    iot = {
      name = "IoT";
      site = "default";
      type = "address-group";
      members = iotIps;
    };
  };
  allIsolationPolicyNames = [
    "Isolation: block blocked clients (source)"
    "Isolation: block blocked clients (destination)"
    "Isolation: block blocked clients (VPN source)"
    "Isolation: block blocked clients (VPN destination)"
    "Isolation: block blocked clients (Internal to NAS)"
    "Isolation: block blocked clients (VPN to NAS)"
    "Isolation: NAS to piholes"
    "Isolation: Gateway to piholes"
    "Isolation: Clients to Topton"
    "Isolation: VPN to Topton"
    "Isolation: Topton to HA"
    "Isolation: HA to dynamic IoT"
    "Isolation: Clients to dynamic IoT (Internal)"
    "Isolation: VPN to dynamic IoT"
    "Isolation: dynamic IoT to HA"
    "Isolation: IoT to non-HA/piholes"
    "Isolation: Clients to non-IoT/HA/piholes"
    "Isolation: Reolink only from Armour/HA"
    "Isolation: HA to non-IoT/piholes/Reolink"
    "Isolation: piholes to non-piholes"
    "Isolation: unclassified hosts to non-piholes"
    "Isolation: VPN to non-IoT/HA/piholes"
    "Isolation: VPN to Reolink"
    "Isolation: Internal to VPN new connections"
    "Isolation: VPN to VPN new connections"
    "Isolation: Gateway to Reolink"
  ];
  retiredPolicyNames = [ "Allow NAS" "VPN NAS" "Direct HA" ];
  excludedPolicyNames = allIsolationPolicyNames ++ retiredPolicyNames;
  desiredPolicies = desiredResources.unifi_firewall_policy or { };
  desiredGroups = desiredResources.unifi_firewall_group or { };
  retainedPolicies =
    if isolationEnabled then
      lib.filterAttrs (name: value: !(builtins.elem (value.name or "") excludedPolicyNames)) desiredPolicies
    else
      desiredPolicies;
  retainedGroups =
    if isolationEnabled then
      lib.filterAttrs (name: value: !(builtins.elem (value.name or "") [ "Clients" "IoT" ])) desiredGroups
    else
      desiredGroups;
  originalExcludedPolicyAddresses = lib.attrNames (
    lib.filterAttrs (name: value: builtins.elem (value.name or "") excludedPolicyNames) desiredPolicies
  );
  originalExcludedGroupAddresses = lib.attrNames (
    lib.filterAttrs (name: value: builtins.elem (value.name or "") [ "Clients" "IoT" ]) desiredGroups
  );
  excludedImportAddresses =
    if isolationEnabled then
      map (name: "unifi_firewall_policy.${name}") originalExcludedPolicyAddresses
      ++ map (name: "unifi_firewall_group.${name}") originalExcludedGroupAddresses
    else
      [ ];
  retargetClientImport =
    entry:
    let
      matches = lib.filter (host: (entry.to or "") == "unifi_client.client_${macHex host.mac}") hosts;
    in
    if matches == [ ] then
      entry
    else
      entry
      // {
        to = "unifi_client.inventory_${macHex (builtins.head matches).mac}";
      };
  imports = map retargetClientImport (
    lib.filter (entry: !builtins.elem (entry.to or "") excludedImportAddresses) (desiredConfig.import or [ ])
  );
  wlans = desiredResources.unifi_wlan or { };
  mappedHosts = wlanName: lib.filter (host: host.wifi != null && host.wifi == wlanName) hosts;
  updateWlan =
    name: value:
    let
      mapped = mappedHosts (value.name or "");
    in
    if mapped == [ ] then
      value
    else
      let
        oldFilter =
          if builtins.isAttrs (wlanFilters.${name} or null) then
            wlanFilters.${name}
          else if builtins.isAttrs (value.mac_filter or null) then
            value.mac_filter
          else
            { };
        oldList =
          if oldFilter ? list && oldFilter.list != null then oldFilter.list else value.mac_filter_list or [ ];
        list = lib.unique (map normalizeMac (oldList ++ map (host: host.mac) mapped));
      in
      value
      // {
        mac_filter = {
          enabled = true;
          policy = "allow";
          inherit list;
        };
      };
  updatedWlans = lib.mapAttrs updateWlan wlans;
  resources =
    (desiredResources // {
      unifi_client = retainedClients // generatedClients;
      unifi_wlan = updatedWlans;
    })
    // lib.optionalAttrs isolationEnabled {
      unifi_firewall_policy = retainedPolicies // isolationPolicies;
      unifi_firewall_group = retainedGroups // isolationGroups;
    };
in
{
  resource = resources;
  import = imports;
  locals = desiredConfig.locals or { };
  data = lib.optionalAttrs isolationEnabled {
    unifi_firewall_zone = {
      internal = {
        name = "Internal";
        site = "default";
      };
      vpn = {
        name = "Vpn";
        site = "default";
      };
      gateway = {
        name = "Gateway";
        site = "default";
      };
      nas = {
        name = "NAS";
        site = "default";
      };
    };
  };

  provider.unifi = {
    api_url = "\${var.udm_url}";
    api_key = "\${var.udm_api_key}";
    site = "default";
    allow_insecure = true;
  };

  terraform = {
    required_providers.unifi = {
      source = "ubiquiti-community/unifi";
      version = "0.70.2";
    };
    backend.local.path = statePath;
    encryption = {
      key_provider.pbkdf2.udm_state.passphrase = "\${var.udm_state_passphrase}";
      method.aes_gcm.udm_state.keys = "\${key_provider.pbkdf2.udm_state}";
      state = {
        method = "method.aes_gcm.udm_state";
        enforced = true;
      };
      plan = {
        method = "method.aes_gcm.udm_state";
        enforced = true;
      };
    };
  };

  variable = {
    udm_url = {
      type = "string";
    };
    udm_api_key = {
      type = "string";
      sensitive = true;
    };
    udm_state_passphrase = {
      type = "string";
      sensitive = true;
    };
  };
}
