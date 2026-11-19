{
  inputs,
  pkgs,
}:

let
  inherit (pkgs)
    callPackage
    pkgsi686Linux
    ;
in
{
  ath11k-firmware = callPackage ./ath11k-firmware { };

  firefox-gnome-theme = callPackage ./firefox-gnome-theme { src = inputs.firefox-gnome-theme; };

  mfc9130cw-cupswrapper = callPackage ./mfc9130cwcupswrapper { };
  mfc9130cwlpr = pkgsi686Linux.callPackage ./mfc9130cwlpr { };

  notmuch-notify = callPackage ./notmuch-notify {
    src = inputs.notmuch-notify;
  };

  paperwm = callPackage ./paperwm { src = inputs.paperwm; };

  plex-plexpass = callPackage ./plex-plexpass { };
  plexRaw-plexpass = callPackage ./plex-plexpass/raw.nix { };

  sed-opal-unlocker = callPackage ./sed-opal-unlocker { };

  sedcli = callPackage ./sedcli { src = inputs.sedcli; };

  xcompose = callPackage ./xcompose { };

  vertical-overview = callPackage ./vertical-overview { src = inputs.vertical-overview; };
}
