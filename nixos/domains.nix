let
  domains = {
    jellyfin_domain = "jellyfin.nequissimus.com";
    immich_domain = "immich.nequissimus.com";
    ha_domain = "ha.nequissimus.com";
    kiwix_domain = "kiwix.nequissimus.com";
    vaultwarden_domain = "vault.nequissimus.com";
    rpi4b_domain = "rpi4b.nequissimus.com";
    opi5plus_domain = "opi5plus.nequissimus.com";
  };

  cluster_members = [
    {
      host = domains.opi5plus_domain;
      ip = "10.0.0.54";
    }
    {
      host = domains.rpi4b_domain;
      ip = "10.0.0.53";
    }
  ];

  routes = cluster_members ++ [
    {
      host = domains.jellyfin_domain;
      ip = "10.102.0.37";
    }
    {
      host = domains.immich_domain;
      ip = "10.102.0.37";
    }
    {
      host = domains.ha_domain;
      ip = "10.102.0.37";
    }
    {
      host = domains.kiwix_domain;
      ip = "10.102.0.37";
    }
    {
      host = domains.vaultwarden_domain;
      ip = "10.102.0.37";
    }
  ];
in
{
  inherit domains cluster_members routes;
}
