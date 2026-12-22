{ config, lib, ... }:

{
  age.secrets.godaddy = {
    file = ../secrets/godaddy.age;
    owner = "acme";
    group = "acme";
    mode = "0400";
  };

  age.identityPaths = [ "/var/lib/agenix/recovery-pq.identity" ];

  systemd.services = lib.mapAttrs' (
    cert: _: lib.nameValuePair "acme-order-renew-${cert}" {
      after = [ "agenix-install-secrets.service" "agenix-chown.service" ];
      requires = [ "agenix-install-secrets.service" ];
    }
  ) config.security.acme.certs;

  security.acme = {
    acceptTerms = true;
    defaults = {
      email = "nequissimus@protonmail.com";
      dnsProvider = "godaddyv3";
      dnsResolver = "1.1.1.1:53";
      environmentFile = config.age.secrets.godaddy.path;
    }
    // lib.optionalAttrs (config.networking.hostName == "rpi4b") {
      dnsPropagationCheck = true;
    }
    // lib.optionalAttrs (config.networking.hostName != "rpi4b") {
      dnsAuthoritativePropagationCheck = false;
      dnsRecursivePropagationCheck = true;
    };
  };
}
