{
  inputs,
  self,
  pkgs,
  config,
  lib,
  modulesPath,
  globals,
  ...
}:
{
  imports = [
    (modulesPath + "/installer/scan/not-detected.nix")
    (modulesPath + "/profiles/qemu-guest.nix")

    self.nixosModules.system.directories
    self.nixosModules.system.nix
    self.nixosModules.services.kube

    inputs.disko.nixosModules.disko
  ];

  networking.firewall = {
    trustedInterfaces = [
      "wg0"
      "incusbr0"
      "cni0"
    ];
    allowedTCPPorts = [2222];
    interfaces.enp2s0 = {
      allowedTCPPorts = [8096];
    };
  };

  services.openssh = {
    enable = true;
    ports = [2200];
    settings = {
      PasswordAuthentication = true;
    };
  };

  environment.systemPackages = with pkgs; [
    curl
    gitMinimal
  ];
  

  users.users = {
    root = {
      openssh.authorizedKeys.keys = [
        "ssh-mldsa44-ed25519 AAAAE3NzaC1tbGRzYTQ0LWVkMjU1MTkAAAVAXvgIv7OdXY7UTFfy4H1BSZ90ZKRHPcxwSJxBg+UFupUWegWnITpMNIsCQ714EcoM8TNqWBryR5pRSoY1INmz5Wx5Gjeh/BnmV4xs2ZHfduSZd68dwn5bmeLe86RlyCOJa5hdd3N3jQGjMv3603VN5ShPNJfAaMaHP3XargDPGbuPl/zmBsvOljGAB6xZ52kfsqQkoLoB+NZ/BAKvXhgBcqhQ6xKtpnFd/SGg0kF9Xfn+ZaRbgjF0GGXc7vrzWafM96SIL6PvqHLyqPSWoDrZo3/hVIjZ/BnDPRHfPLR3btMiuo5UcEIEbrwSV0iAUoiRKY/diyhrhN0j4H0Kx5jsX+tSLCSF6v1yrzRk5pf2eP+ffOYJC2JJVNJpIpX52zEusqnDBJvCKgou9TF9vYqxvOG91DyP9oyKPpy3SI2REDIhCUNW+uNUOIzTfXgFBkO+o4kqMdJpDg2o6coZwH5sQA0qPRZv85Wy3rgzk2XpH7YE37McYEHPczvyGNWP/TjULpzHEzgg29LE4ZDa/2ppPn30m27zKX9lLNOkZaV7dAw0gID94TnZGvARkgwpeNsqehcJUHEZBKFMoKtXwlp0Z0nNTKBxnHgrB0ZW0EnEhukiPVL0lebp6kn7MpvfVVIUCRzjkF/IpykblbW0SfTE7+4TcNiF60ZV2/ju8sYxjcFFxrUcqWghS1Y5aY8chp9Z15qDZ5N90rKV7fpJM+wxfGzBr8S2WtzP81JCu1w0jlGId1o6CQgLphAQ0u1XoRn3RqyTPT4HCTlfwwK7+1/sip/30OogJmcwuSCyG9W584P3lEvFG74c0NAZ568d4zLylkotRtGTEqnbTt6CGIV0FcOXZ3+SrjUvHWQE88na1kUShNPNinJ8/BdU+iJzRoQYqA/uF+5QEcF6LWMKY8Es8DpaJEgPDRrKgHHMmYLLrxWhOC26yBq/8XsyO0mVEYQfwi/AvhQLLUc6HEIiEMl6GUoq83+YMk75CUaH/PHsBQ9GxZb6xTgvghUYvokBeEtoPi61/HIVwIZ5hXAkJn++AZMgrD3hck3uCd5VEfRWNfP8mTEDUTgkcAzHbi+U8bNIKKGefkaYRxWDCZGEssmrezFHzqUJFIvDLqMugohjMllFExurRoDEaNVVtM+7akRtLQlL0yGx2nqDqkdJpBFXWkhhdx9+oGsU0LludDGDQF9TxJT7LiP/gV9oJDd6c6opym/K7D6bnj5uzNMflNi9l+3KYJxBZXqqb6g0VLvGwHYMZU0+VsMGIf2+vBMpeW2TFzQV+Zd/kazyTF8f3jYTgdFajwinrmPxFLbNqrYxEetjllaFW4mRgro+tr6edr+GQVV1PqwftMMfirruYcJmBY3Yi9rHbpTYzc/8FP2mYHC9RbHD+EjzWLaLbN9Pphdhlwpc1o/K7FPkCZTq6OxrZGRo4r5fUXSW8D5fl2gQ1q/4tgO37fp9wtL1qyw7O5aB+pmYSJShebp6GYR0A/yXYfItKoef1AuBUs+Q4TbTMG6sSfPm86IQ/Y8sBRY0XyPu5Q6t3mx8Mmo10lMqV8lQY5cDboM9uLuvSJEJTuloyuSw6RXy7AHJLtYmApgEur/Z+8EQF8Kh2IijJaEFO7oeW33dubNTJheEcvo7pW4eQ+lQ3LnLjVSRZFkhohRaD2SpctceB87gX//ZxTRFF8wl51j5n4R5LlrYPi1p2vTBUMt76Na2uo5w0ZOaRezmw34fhoLwOyptSG42O1HVYmP2sqGASaJqK0Tnt+P5h8VxBbtJLMbrXB9VItSQPYaU8O66 spl3g"
      ];
    };
  };

  users.users.files = {
    isNormalUser = true;
    group = "files";
    uid = 1000;
    linger = true;
    extraGroups = [
      "music"
      "images"
    ];
  };

  createPaths."/srv/files" = {
    owner = "files";
    permissions = "0770";
    group = "files";
    subPaths = {
      "music".group = "music";
      "images".group = "images";
      "tv" = {};
      "movies" = {};
      "torrents" = {};
    };
  };

  age.secrets.wg-priv-key = {
    rekeyFile = ../../secrets/home/wg-priv.key.age;
  };

  networking.wg-quick = {
    interfaces.wg0 = {
      address = ["10.1.1.4/32"];
      listenPort = 51820;

      privateKeyFile = config.age.secrets.wg-priv-key.path;

      peers = [
        {
          endpoint = "${globals.domain}:51820";
          publicKey = "1RwEOL8br97Mujhz3fkfYKcxUFNHYAmt5JbWTbR3ihE=";
          allowedIPs = ["10.1.1.1/32"];
          persistentKeepalive = 25;
        }
      ];
    };
  };

  age.secrets.kube-sops-key = {
    rekeyFile = ../../secrets/home/kube-sops.key.age;
  };

  age.secrets.kube-token = {
    rekeyFile = ../../secrets/home/kube-token.key.age;
  };

  kube = {
    enable = true;
    tokenFile = config.age.secrets.kube-token.path;
    sopsKeyFile = config.age.secrets.kube-sops-key.path;
    nodeIP = "10.1.1.4";
  };

  services.yggdrasil = {
    enable = true;
    persistentKeys = true;

    settings = {
      Peers= [
        tcp://37.186.113.100:1514
        wss://ygg-evn-1.wgos.org:443
      ];

      IfName = "ygg0";

      NodeInfo = {
        name = config.networking.hostName;
        location = "Armenia";
      };
    };
  };
}
