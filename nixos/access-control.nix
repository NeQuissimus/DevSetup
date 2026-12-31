let
  armour = "10.0.10.2";
  webSources = [
    armour
    "192.168.3.2"
    "192.168.3.3"
    "10.0.17.1"
    "10.0.17.5"
  ];
in
{
  inherit armour;
  web = webSources;
  jellyfin = webSources ++ [
    "10.0.18.1"
    "10.0.18.2"
    "10.0.0.61"
    "10.0.12.4"
    "10.0.12.5"
  ];
  nginxAcl =
    sources:
    builtins.concatStringsSep "\n" (map (source: "allow ${source};") sources ++ [ "deny all;" ]);
}
