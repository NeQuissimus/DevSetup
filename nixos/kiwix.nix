{ pkgs, ... }:
{
  services.kiwix-serve = {
    enable = true;

    library = {
      gutenberg = pkgs.fetchurl {
        url = "https://lb.download.kiwix.org/zim/books/gutenberg_en_lcc-pr_2026-11a.zim";
        sha256 = "c46ee527e2b8115a8b459577a7daa3afcf824d90d7f0fa39995c12d07ff7c11f";
      };
      libretexts_chem = pkgs.fetchurl {
        url = "https://lb.download.kiwix.org/zim/libretexts/libretexts.org_en_chem_2025-01.zim";
        sha256 = "83ba2fbfe36d72abe919661de5548103bb6674749bc26531cd61f83d8a825764";
      };
      libretexts_eng = pkgs.fetchurl {
        url = "https://lb.download.kiwix.org/zim/libretexts/libretexts.org_en_eng_2025-01.zim";
        sha256 = "3d4b25d03082172f4793625163b366a7d21655a5f8868d0758a9c3649ce9d5c2";
      };  
      libretexts_geo = pkgs.fetchurl {
        url = "https://lb.download.kiwix.org/zim/libretexts/libretexts.org_en_geo_2026-01.zim";
        sha256 = "ffceff9d0d14dbd2e154c6734658257daf301bde18962ee0d87aa1dd0d5cfaef";
      };
      libretexts_math = pkgs.fetchurl {
        url = "https://lb.download.kiwix.org/zim/libretexts/libretexts.org_en_math_2026-01.zim";
        sha256 = "7a07f9a4c7ad1ca51c300d573bc74df27a5556f7c4c6fe9407bc337ad9b7b4c8";
      };
      libretexts_physics = pkgs.fetchurl {
        url = "https://lb.download.kiwix.org/zim/libretexts/libretexts.org_en_phys_2026-01.zim";
        sha256 = "ace498581e085093cc86383439342d9ff5a4604bd87f6b82448c019e1264830f";
      };
      maps = pkgs.fetchurl {
        url = "https://lb.download.kiwix.org/zim/maps/maps_en_canada_2026-06.zim";
        sha256 = "0ff4020424da52bfa2218ad02a3d604c6d73d6b3c6d3c84b39edc2088418c4ac";
      };
      medline = pkgs.fetchurl {
        url = "https://lb.download.kiwix.org/zim/zimit/medlineplus.gov_en_all_2025-01.zim";
        sha256 = "3ce8933e8b249cf685f5f108e8f10d9a7e3becb2ee4e91f3aedb5b0cf4d2e596";
      };
      ready_gov = pkgs.fetchurl {
        url = "https://lb.download.kiwix.org/zim/zimit/ready.gov_en_all_2026-10.zim";
        sha256 = "c88ce03db2a6dd855c1075d87abb6dceac678718e0dd3fa7912009469b9ca225";
      };
      wikimed = pkgs.fetchurl {
        url = "https://lb.download.kiwix.org/zim/wikipedia/wikipedia_en_medicine_maxi_2026-10.zim";
        sha256 = "9a1570f2f346aa18694ee520e0483f19b7447f69e0970e2f727c53ccf0dcc7d6";
      };
      wikipedia = pkgs.fetchurl {
        url = "https://lb.download.kiwix.org/zim/wikipedia/wikipedia_en_all_nopic_2026-06.zim";
        sha256 = "441a56d9e05b2d98f8ae9acb7986a513ed47904d73852c92dc6b7d50baa122e5";
      };
      wikisource = pkgs.fetchurl {
        url = "https://lb.download.kiwix.org/zim/wikisource/wikisource_en_all_maxi_2026-09.zim";
        sha256 = "e708fde1d8f69f40caba4c6840e7a8dcccbd20a0eedc9a84b461108aae096a74";
      };
      wiktionary = pkgs.fetchurl {
        url = "https://lb.download.kiwix.org/zim/wiktionary/wiktionary_en_all_nopic_2026-11.zim";
        sha256 = "a2909d79f62ae05b644310566d68e766100fe7cdd5a061b0e4f2a585c853b8fb";
      };
    };

    address = "ipv4";
    openFirewall = false;
    port = 8082;
  };
}