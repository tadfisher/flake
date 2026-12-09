{
  config,
  lib,
  pkgs,
  ...
}:
with lib;

let
  tailscaleIPv4 = "100.102.140.2";

  lanInterfaces = [
    "enp3s0"
    "enp4s0"
  ];

  lanOnlyRuleset = pkgs.writeText "lan-only.nft" ''
    table inet lan-only
    delete table inet lan-only
    table inet lan-only {
      chain input {
        type filter hook input priority filter; policy accept;
        iifname != { ${concatMapStringsSep ", " (i: ''"${i}"'') lanInterfaces} } accept
        ct state established,related accept
        udp dport ${toString config.services.tailscale.port} accept
        ip saddr 10.0.0.0/8 accept
        meta nfproto ipv4 drop
      }
    }
  '';
in
{
  imports = [
    ../profiles/core.nix
    ../profiles/media.nix
    ../profiles/seedbox.nix
    ../profiles/bastion.nix
    ../profiles/services/sshd.nix
    ../profiles/services/vaultwarden.nix
    ../profiles/users/nicki.nix
    ../profiles/users/tad.nix
    ../profiles/uefi.nix
  ];

  boot = {
    initrd.availableKernelModules = [
      "ahci"
      "ehci_pci"
      "nvme"
      "sd_mod"
      "usbhid"
      "usb_storage"
      "xhci_pci"
    ];
    kernelModules = [
      "kvm-intel"
      "ip6_tables"
    ];
    kernelParams = [
      "mitigations=off"
    ];
  };

  environment.systemPackages = with pkgs; [
    bind
    bridge-utils
    iptables
    psmisc
    wget
  ];

  fileSystems = {
    "/" = {
      device = "/dev/disk/by-label/system";
      fsType = "btrfs";
      options = [ "subvol=nixos" ];
    };

    "/mnt/system" = {
      device = "/dev/disk/by-label/system";
      fsType = "btrfs";
    };

    "/boot" = {
      device = "/dev/disk/by-partlabel/efi-nixos";
      fsType = "vfat";
    };

    "/mnt/data" = {
      device = "/dev/sda";
      fsType = "btrfs";
    };

    "/srv/backup" = {
      device = "/dev/sda";
      fsType = "btrfs";
      options = [
        "subvol=backup"
        "compress-force=zstd"
      ];
    };

    "/srv/mail" = {
      device = "/dev/sda";
      fsType = "btrfs";
      options = [
        "subvol=mail"
        "compress-force=zstd"
      ];
    };

    "/srv/media" = {
      device = "/dev/sda";
      fsType = "btrfs";
      options = [
        "subvol=media"
        "compress-force=zstd"
      ];
    };

    "/srv/torrents" = {
      device = "/dev/sda";
      fsType = "btrfs";
      options = [
        "subvol=torrents"
        "compress-force=zstd"
      ];
    };

    "/srv/steam" = {
      device = "/dev/sda";
      fsType = "btrfs";
      options = [
        "subvol=steam"
        "compress-force=zstd"
      ];
    };
  };

  networking.hosts = mkIf (tailscaleIPv4 != null) {
    ${tailscaleIPv4} = attrNames config.services.nginx.virtualHosts;
  };

  nix = {
    gc = {
      automatic = true;
      dates = "weekly";
      options = "--delete-older-than 7d";
    };
    settings.max-jobs = 4;
    optimise.automatic = true;
  };

  security.polkit.enable = true;

  services = {
    btrfs.autoScrub = {
      enable = true;
      fileSystems = [
        "/mnt/data"
        "/mnt/system"
      ];
    };

    iperf3.enable = true;

    resolved.settings.Resolve.DNSStubListenerExtra = mkIf (tailscaleIPv4 != null) tailscaleIPv4;

    tailscale = {
      enable = true;
      extraSetFlags = [ "--accept-dns=false" ];
    };

    nfs.server = {
      enable = true;
      exports = ''
        /srv *(insecure,rw,sync,no_subtree_check,crossmnt)
      '';
    };

    samba = {
      enable = true;
      # CephFS pulls in the heavy, currently-broken ceph build (and its
      # cython_0 metadata-check failure); we don't use CephFS here.
      package = pkgs.samba4Full.override { enableCephFS = false; };
      openFirewall = true;
      settings = {
        global = {
          workgroup = "WORKGROUP";
          "server string" = "kepler";
          "netbios name" = "kepler";
          "security" = "user";
          "use sendfile" = "yes";
          interfaces = "lo enp3s0 enp4s0";
          "bind interfaces only" = "yes";
          "hosts allow" = "10.0.0.0/8 127.0.0.1 localhost";
          "hosts deny" = "0.0.0.0/0";
          "guest account" = "nobody";
          "server smb encrypt" = "required";
        };
        backup = {
          path = "/srv/backup";
          browseable = "yes";
          "read only" = "no";
          "guest ok" = "no";
          "create mask" = "0664";
          "directory mask" = "0775";
          "force group" = "backup";
          "valid users" = "tad nicki";
        };
      };
    };

    samba-wsdd = {
      enable = true;
      openFirewall = true;
    };

    transmission.settings = {
      download-dir = "/srv/media/.incoming";
    };

    unifi = {
      enable = true;
      mongodbPackage = pkgs.mongodb-7_0;
      openFirewall = true;
      unifiPackage = pkgs.unifi;
    };
  };

  systemd.network = {
    networks = {
      "40-enp3s0" = {
        name = "enp3s0";
        DHCP = "ipv4";
        networkConfig = {
          DNSSEC = "allow-downgrade";
          EmitLLDP = "nearest-bridge";
          MulticastDNS = true;
        };
        linkConfig.Multicast = true;
        dhcpConfig.UseDomains = true;
      };
      "40-enp4s0" = {
        name = "enp4s0";
        DHCP = "ipv4";
        networkConfig = {
          DNSSEC = "allow-downgrade";
          EmitLLDP = "nearest-bridge";
          MulticastDNS = true;
        };
        linkConfig.Multicast = true;
        dhcpConfig.UseDomains = true;
      };
    };
  };

  systemd.services.lan-only-filter = {
    description = "Drop public IPv4 connections arriving on LAN interfaces";
    wantedBy = [ "multi-user.target" ];
    before = [ "network-pre.target" ];
    wants = [ "network-pre.target" ];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
      ExecStart = "${pkgs.nftables}/bin/nft -f ${lanOnlyRuleset}";
      ExecStop = "${pkgs.nftables}/bin/nft delete table inet lan-only";
    };
  };

  users = {
    groups = {
      games.gid = 1001;
      # TODO Fix kepler NFS permissions
      media.gid = 2000;
      backup.gid = 2002;
    };
  };

  virtualisation.libvirtd.enable = true;

  system.stateVersion = "21.03";
}
