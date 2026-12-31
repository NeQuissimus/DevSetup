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
  imports = map retargetClientImport (desiredConfig.import or [ ]);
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
  resources = desiredResources // {
    unifi_client = retainedClients // generatedClients;
    unifi_wlan = updatedWlans;
  };
in
{
  resource = resources;
  import = imports;
  locals = desiredConfig.locals or { };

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
