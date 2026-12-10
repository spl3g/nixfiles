{
  self,
  config,
  inputs,
  ...
}:
{
  imports = [
    ./disk-config.nix
    ./hardware-configuration.nix
  ];
  
  networking.hostName = "ltrr-pad";  
  networking.nftables.enable = true;
  networking.networkmanager.enable = true;

  # DoT TODO: extract into a module
  networking = {
    nameservers = [ "127.0.0.1" "::1" ];
    dhcpcd.extraConfig = "nohook resolv.conf";
    networkmanager.dns = "none";
  };

  services.dnscrypt-proxy = {
    enable = true;
    upstreamDefaults = true;
    settings = {
      ipv6_servers = true;
      block_ipv6 = false;
      require_dnssec = true;
      require_nolog = false;
      require_nofilter = true;
    };
  };


  services.logind.lidSwitchExternalPower = "ignore";

  boot.loader = {
    systemd-boot.enable = true;
    efi.canTouchEfiVariables = true;
  };

  age.rekey = {
    hostPubkey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIMdLeTuUxVIdgYCW74OUpXGQI0vTgYYc3dIIBwtX1/4h";
    masterIdentities = ["/home/jerpo/.config/age/keys.txt"];
    storageMode = "local";
    localStorageDir = ./. + "/secrets/rekeyed";
  };

  kube.nodeLabel = [config.networking.hostName];

  system.stateVersion = "24.05";
}
