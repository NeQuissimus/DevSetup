{
  config,
  lib,
  ...
}:
let
  service_domain = "${config.networking.hostName}.nequissimus.com";

  allowed_domains = [
    "*.amazonaws.com" # AWS
    "api-us.roborock.com" # Roborock
    "awsusor0.fds.api.xiaomi.com" # Roborock
    "cbcrclinear-tor.akamaized.net" # CBC
    "*.edgesuite.net" # Akamai CDN
    "ecsv2.roblox.com" # Roblox tracking
    "go.aftvnews.com" # AFTVNews Downloader
    "*.hf.co" # ML Models
    "huggingface.co" # ML Models
    "i.imgur.com" # Jellyfin covers
    "mqtt-mini.facebook.com" # Facebook messenger
    "mqtt-us.roborock.com" # Roborock
    "*.olg.ca" # OLG
    "*.tile-api.com" # Tile API
    "*.torproject.org" # TOR
    "tr.rbxcdn.com" # Roblox assets
    "track.spe.schoolmessenger.com" # School info
    "wdrfsww247.akamaized.net" # WDR
    "web.poecdn.com" # Path Of Exile website
  ];

  blocked_domains = [
    "api-fp-retry-bj.fengkongcloud.com" # Fingerprinting
    "beacon.shopify.io"
  ];

  blocklists = [
    {
      description = "OISD Big";
      enabled = true;
      type = "block";
      url = "https://big.oisd.nl/";
    }
  ]
  ++ (lib.concatMap
    (
      # https://hagezi-mirror.dnsbunker.org/dlg.html?tif=full&bypass=doh&gambling=full&tiktok=standard&tier=proplus&items=nrd-7%2Cnrd-14-8%2Cnrd-21-15%2Cnrd-28-22%2Cnrd-35-29%2Choster%2Cdyndns%2Cnosafesearch%2Canti-piracy%2Cnsfw%2Cnative-amazon%2Cnative-apple%2Cnative-huawei%2Cnative-winoffice%2Cnative-samsung%2Cnative-lgwebos%2Cnative-roku%2Cnative-vivo%2Cnative-oppo-realme%2Cnative-xiaomi&tool=pi-hole
      # https://hagezi-mirror.dnsbunker.org/dlg.html?src=codeberg&tif=full&bypass=doh&gambling=full&tiktok=standard&tier=proplus&items=nrd-7%2Cnrd-14-8%2Cnrd-21-15%2Cnrd-28-22%2Cnrd-35-29%2Choster%2Cdyndns%2Cnosafesearch%2Canti-piracy%2Cnsfw%2Cnative-amazon%2Cnative-apple%2Cnative-huawei%2Cnative-winoffice%2Cnative-samsung%2Cnative-lgwebos%2Cnative-roku%2Cnative-vivo%2Cnative-oppo-realme%2Cnative-xiaomi&tool=pi-hole
      file: [
        {
          description = "Hazegi (dnsbunker) - ${file}";
          enabled = true;
          type = "block";
          url = "https://hagezi-mirror.dnsbunker.org/adblock/${file}";
        }
        {
          description = "Hazegi (codeberg) - ${file}";
          enabled = true;
          type = "block";
          url = "https://codeberg.org/hagezi/mirror2/raw/branch/main/dns-blocklists/adblock/${file}";
        }
      ])
    [
      "anti.piracy.txt"
      "doh.txt"
      "dyndns.txt"
      "gambling.txt"
      "hoster.txt"
      "native.amazon.txt"
      "native.apple.txt"
      "native.huawei.txt"
      "native.lgwebos.txt"
      "native.oppo-realme.txt"
      "native.roku.txt"
      "native.samsung.txt"
      "native.tiktok.txt"
      "native.vivo.txt"
      "native.winoffice.txt"
      "native.xiaomi.txt"
      "nosafesearch.txt"
      "nrd14-8.txt"
      "nrd21-15.txt"
      "nrd28-22.txt"
      "nrd35-29.txt"
      "nrd7.txt"
      "nsfw.txt"
      "pro.plus.txt"
      "tif.txt"
    ]
  )
  ++ [
    {
      description = "Steven Black (github) - Hosts + Fakenews + Gambling + Porn";
      enabled = true;
      type = "block";
      url = "https://raw.githubusercontent.com/StevenBlack/hosts/master/alternates/fakenews-gambling-porn/hosts";
    }
    {
      description = "Steven Black (sbc) - Hosts + Fakenews + Gambling + Porn";
      enabled = true;
      type = "block";
      url = "http://sbc.io/hosts/alternates/fakenews-gambling-porn/hosts";
    }
  ];
in
{
  imports = [ ./acme.nix ];

  environment.etc."dns-allowlist.txt".text = builtins.concatStringsSep "\n" allowed_domains;
  environment.etc."dns-blocklist.txt".text = builtins.concatStringsSep "\n" blocked_domains;

  security.acme.certs.${service_domain} = {
    domain = service_domain;
    group = "nginx";
    extraLegoRunFlags = [ "--dns.propagation.wait=60s" ];
    extraLegoRenewFlags = [ "--dns.propagation.wait=60s" ];
  };

  networking.firewall.allowedTCPPorts = [ 443 ];

  services = {
    pihole-ftl = {
      enable = true;

      lists = blocklists ++ [
        {
          description = "Custom allowlist";
          enabled = true;
          type = "allow";
          url = "file:///etc/dns-allowlist.txt";
        }
        {
          description = "Custom blocklist";
          enabled = true;
          type = "block";
          url = "file:///etc/dns-blocklist.txt";
        }
      ];

      openFirewallDNS = true;
      openFirewallWebserver = false;

      settings = {
        webserver.acl = "+127.0.0.1";

        dns = {
          blockTTL = 3600; # Seconds

          cache = {
            size = 5000;
            optimizer = 7200; # Seconds
          };

          domain.name = "nequissimus.com";

          hosts = [
            "10.0.0.54 opi5plus.nequissimus.com"
            "10.0.0.53 rpi4b.nequissimus.com"
            "10.102.0.37 jellyfin.nequissimus.com"
            "10.102.0.37 immich.nequissimus.com"
            "10.102.0.37 ha.nequissimus.com"
          ];

          upstreams = [
            "94.140.14.14" # AdGuard Primary
            "94.140.15.15" # AdGuard Secondary
          ];
        };
      };
    };

    pihole-web = {
      enable = true;
      hostName = service_domain;
      ports = [ "127.0.0.1:8080" ];
    };

    nginx = {
      enable = true;
      virtualHosts.${service_domain} = {
        useACMEHost = service_domain;
        onlySSL = true;
        locations."/" = {
          proxyPass = "http://127.0.0.1:8080";
          proxyWebsockets = true;
          recommendedProxySettings = true;
        };
      };
    };
  };
}
