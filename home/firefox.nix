{ pkgs, ... }:
let
  bm = name: url: { inherit name url; };
  disabled = {
    Enabled = false;
  };
  disabled_locked = {
    Enabled = false;
    Locked = true;
  };
  ext_hide = {
    default_area = "menupanel";
    installation_mode = "force_installed";
    updates_disabled = false;
  };
  ext_show = {
    default_area = "navbar";
    installation_mode = "force_installed";
    updates_disabled = false;
  };
  perm_none = {
    Allow = [ ];
    BlockNewRequests = true;
    Locked = true;
  };
  perm_none_autoplay = {
    Allow = [ ];
    Locked = true;
    Default = "block-audio-video";
  };
  pol_isolate = id: matches: {
    Match = matches;
    Policies = {
      Container = { inherit id; };
      HttpsOnly = true;
    };
  };
in
{
  programs.firefox = {
    enable = true;

    package = pkgs.firefox;

    policies = {
      AIControls = {
        Default = {
          Locked = true;
          Value = "blocked";
        };
      };
      AppAutoUpdate = false;
      AutofillAddressEnabled = false;
      AutofillCreditCardEnabled = false;
      BackgroundAppUpdate = false;
      BlockAboutAddons = true;
      BlockAboutConfig = true;
      BlockAboutProfiles = true;
      BlockAboutSupport = true;
      BrowserDataBackup = {
        AllowBackup = false;
        AllowRestore = false;
      };
      ClearOnShutdown = {
        BrowsingHistoryAndDownloads = false;
        Cache = true;
        CookiesAndStorage = false;
        FormData = true;
      };
      DefaultBrowserSettingEnabled = false;
      DefaultDownloadDirectory = "\${home}/Downloads";
      DefaultSerialGuardSetting = 2;
      DisableAccounts = true;
      DisableAppUpdate = true;
      DisableFeedbackCommands = true;
      DisableFirefoxAccounts = true;
      DisableFirefoxScreenshots = true;
      DisableFirefoxStudies = true;
      DisableForgetButton = true;
      DisableFormHistory = true;
      DisableLaunchOnLogin = true;
      DisableMasterPasswordCreation = true;
      DisablePasswordReveal = true;
      DisablePocket = true;
      DisablePrivateBrowsing = true;
      DisableProfileImport = true;
      DisableRemoteImprovements = true;
      DisableSafeMode = true;
      DisableSecurityBypass = {
        SafeBrowsing = true;
      };
      DisableSetDesktopBackground = true;
      DisableSystemAddonUpdate = true;
      DisableTelemetry = true;
      DisableThirdPartyModuleBlocking = true;
      DisplayBookmarksToolbar = "always";
      DisplayMenuBar = "default-off";
      DontCheckDefaultBrowser = true;
      DownloadDirectory = "\${home}/Downloads";
      EnableTrackingProtection = {
        Cryptomining = true;
        EmailTracking = true;
        Fingerprinting = true;
        Locked = true;
        SuspectedFingerprinting = true;
        Value = true;
      };
      EncryptedMediaExtensions = {
        Enabled = true;
        Locked = true;
      };
      ExtensionSettings = {
        "*" = {
          installation_mode = "blocked";
        };
        "deArrow@ajay.app" = ext_hide;
        "seventv-next@7tv.app" = ext_hide;
        "sponsorBlocker@ajay.app" = ext_hide;
        "uBlock0@raymondhill.net" = ext_show;
        "{3c79db25-5fc9-4386-aaf7-0aaf5e07930f}" = ext_hide; # Vertical Twitch
        "{3c9b993f-29b9-44c2-a913-def7b93a70b1}" = ext_hide; # Twitch Points Autoclicker
      };
      FirefoxHome = {
        Highlights = false;
        Locked = true;
        Pocket = false;
        Search = false;
        Snippets = false;
        SponsoredPocket = false;
        SponsoredStories = false;
        SponsoredTopSites = false;
        Stories = false;
        TopSites = false;
        Widgets = disabled;
      };
      FirefoxSuggest = {
        ImproveSuggest = false;
        Locked = true;
        OnlineEnabled = false;
        SponsoredSuggestions = false;
        WebSuggestions = false;
      };
      GenerativeAI = disabled_locked;
      HttpsOnlyMode = "force_enabled";
      IPProtectionAvailable = false;
      LocalNetworkAccess = {
        BlockTrackers = true;
        Enabled = true;
        Locked = true;
      };
      ManagedBookmarks = [
        (bm "1Password" "https://my.1password.com/app")
        (bm "DNS 53" "https://rpi4b.nequissimus.com/")
        (bm "DNS 54" "https://opi5plus.nequissimus.com/")
        (bm "Home Assistant" "https://ha.nequissimus.com/dashboard-dashboard/0")
        (bm "Immich" "https://immich.nequissimus.com/photos")
        (bm "Jellyfin" "https://jellyfin.nequissimus.com/web/#/home")
        (bm "Kiwix" "https://kiwix.nequissimus.com/")
        (bm "Proton" "https://account.proton.me/apps")
        (bm "Supercars" "https://www.supercars.com/superview")
        (bm "Twitch" "https://www.twitch.tv/")
        (bm "Unifi" "https://10.0.0.2/network/default/dashboard")
        (bm "Vaultwarden" "https://vault.nequissimus.com")
        (bm "YouTube" "https://www.youtube.com/feed/subscriptions")
      ];
      NewTabPage = false;
      NoDefaultBookmarks = true;
      OfferToSaveLogins = false;
      PasswordManagerEnabled = false;
      Permissions = {
        AutoPlay = perm_none_autoplay;
        Camera = perm_none;
        Clipboard = perm_none;
        Location = perm_none;
        Microphone = perm_none;
        Notifications = perm_none;
        ScreenShare = perm_none;
        VirtualReality = perm_none;
      };
      PictureInPicture = disabled_locked;
      Preferences = {
        "browser.urlbar.suggest.bookmark" = {
          Value = true;
          Status = "locked";
        };
      };
      PopupBlocking = {
        Allow = [ ];
      }
      // disabled_locked;
      PostQuantumKeyAgreementEnabled = true;
      PrivateBrowsingModeAvailability = 1;
      PromptForDownloadLocation = false;
      SearchEngines = {
        Add = [
          {
            Method = "GET";
            Name = "ecosia";
            URLTemplate = "https://www.ecosia.org/search?q={searchTerms}";
          }
        ];
        Default = "ecosia";
        PreventInstalls = true;
        Remove = [
          "Bing"
          "DuckDuckGo"
          "Google"
          "Perplexity"
          "Wikipedia (en)"
        ];
        RemoveAll = true;
      };
      SearchSuggestEnabled = false;
      ShowHomeButton = false;
      SitePolicies = [
        (pol_isolate "1password" [ "1password.com" ])
        (pol_isolate "proton" [ "proton.me" ])
        (pol_isolate "supercars" [ "supercars.com" ])
        (pol_isolate "twitch" [ "twitch.tv" ])
        (pol_isolate "youtube" [ "youtube.com" ])
      ];
      SkipTermsOfUse = true;
      SSLVersionMin = "tls1.2";
      StartDownloadsInTempDirectory = false;
      TranslateEnabled = false;
      UserMessaging = {
        ExtensionRecommendations = false;
        FeatureRecommendations = false;
        FirefoxLabs = false;
        Locked = true;
        MoreFromMozilla = false;
        SkipOnboarding = true;
        UrlbarInterventions = false;
      };
      VisualSearchEnabled = false;
      XSLTEnabled = false;
    };
  };
}
