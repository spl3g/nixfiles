{
  lib,
  self,
  pkgs,
  config,
  inputs,
  ...
}:

{
  imports = [
    self.nixosModules.services.nginxProxy
    self.nixosModules.system.nix
  ];
  
  services.openssh = {
    enable = true;
    ports = [2200];
  };

  environment.systemPackages = map lib.lowPrio [
    pkgs.curl
    pkgs.gitMinimal
  ];

  users.users = {
    root = {
      openssh.authorizedKeys.keys = [
        "ssh-mldsa44-ed25519 AAAAE3NzaC1tbGRzYTQ0LWVkMjU1MTkAAAVAXvgIv7OdXY7UTFfy4H1BSZ90ZKRHPcxwSJxBg+UFupUWegWnITpMNIsCQ714EcoM8TNqWBryR5pRSoY1INmz5Wx5Gjeh/BnmV4xs2ZHfduSZd68dwn5bmeLe86RlyCOJa5hdd3N3jQGjMv3603VN5ShPNJfAaMaHP3XargDPGbuPl/zmBsvOljGAB6xZ52kfsqQkoLoB+NZ/BAKvXhgBcqhQ6xKtpnFd/SGg0kF9Xfn+ZaRbgjF0GGXc7vrzWafM96SIL6PvqHLyqPSWoDrZo3/hVIjZ/BnDPRHfPLR3btMiuo5UcEIEbrwSV0iAUoiRKY/diyhrhN0j4H0Kx5jsX+tSLCSF6v1yrzRk5pf2eP+ffOYJC2JJVNJpIpX52zEusqnDBJvCKgou9TF9vYqxvOG91DyP9oyKPpy3SI2REDIhCUNW+uNUOIzTfXgFBkO+o4kqMdJpDg2o6coZwH5sQA0qPRZv85Wy3rgzk2XpH7YE37McYEHPczvyGNWP/TjULpzHEzgg29LE4ZDa/2ppPn30m27zKX9lLNOkZaV7dAw0gID94TnZGvARkgwpeNsqehcJUHEZBKFMoKtXwlp0Z0nNTKBxnHgrB0ZW0EnEhukiPVL0lebp6kn7MpvfVVIUCRzjkF/IpykblbW0SfTE7+4TcNiF60ZV2/ju8sYxjcFFxrUcqWghS1Y5aY8chp9Z15qDZ5N90rKV7fpJM+wxfGzBr8S2WtzP81JCu1w0jlGId1o6CQgLphAQ0u1XoRn3RqyTPT4HCTlfwwK7+1/sip/30OogJmcwuSCyG9W584P3lEvFG74c0NAZ568d4zLylkotRtGTEqnbTt6CGIV0FcOXZ3+SrjUvHWQE88na1kUShNPNinJ8/BdU+iJzRoQYqA/uF+5QEcF6LWMKY8Es8DpaJEgPDRrKgHHMmYLLrxWhOC26yBq/8XsyO0mVEYQfwi/AvhQLLUc6HEIiEMl6GUoq83+YMk75CUaH/PHsBQ9GxZb6xTgvghUYvokBeEtoPi61/HIVwIZ5hXAkJn++AZMgrD3hck3uCd5VEfRWNfP8mTEDUTgkcAzHbi+U8bNIKKGefkaYRxWDCZGEssmrezFHzqUJFIvDLqMugohjMllFExurRoDEaNVVtM+7akRtLQlL0yGx2nqDqkdJpBFXWkhhdx9+oGsU0LludDGDQF9TxJT7LiP/gV9oJDd6c6opym/K7D6bnj5uzNMflNi9l+3KYJxBZXqqb6g0VLvGwHYMZU0+VsMGIf2+vBMpeW2TFzQV+Zd/kazyTF8f3jYTgdFajwinrmPxFLbNqrYxEetjllaFW4mRgro+tr6edr+GQVV1PqwftMMfirruYcJmBY3Yi9rHbpTYzc/8FP2mYHC9RbHD+EjzWLaLbN9Pphdhlwpc1o/K7FPkCZTq6OxrZGRo4r5fUXSW8D5fl2gQ1q/4tgO37fp9wtL1qyw7O5aB+pmYSJShebp6GYR0A/yXYfItKoef1AuBUs+Q4TbTMG6sSfPm86IQ/Y8sBRY0XyPu5Q6t3mx8Mmo10lMqV8lQY5cDboM9uLuvSJEJTuloyuSw6RXy7AHJLtYmApgEur/Z+8EQF8Kh2IijJaEFO7oeW33dubNTJheEcvo7pW4eQ+lQ3LnLjVSRZFkhohRaD2SpctceB87gX//ZxTRFF8wl51j5n4R5LlrYPi1p2vTBUMt76Na2uo5w0ZOaRezmw34fhoLwOyptSG42O1HVYmP2sqGASaJqK0Tnt+P5h8VxBbtJLMbrXB9VItSQPYaU8O66 spl3g"
      ];
    };
  };

  age.secrets.wg-priv-key = {
    rekeyFile = ../../secrets/cloud/wg-priv.key.age;
  };
  networking.wg-quick = {
    interfaces.wg0 = {
      address = ["10.1.1.1/32"];
      listenPort = 51820;

      privateKeyFile = config.age.secrets.wg-priv-key.path;

      preUp = ''
        sysctl -w net.ipv4.ip_forward=1
        iptables -t nat -A POSTROUTING -s 10.1.1.3/32 -o ens3 -j MASQUERADE
        iptables -t nat -A POSTROUTING -s 10.1.1.2/32 -o ens3 -j MASQUERADE
      '';

      postDown = ''
        sysctl -w net.ipv4.ip_forward=0
        iptables -t nat -D POSTROUTING -s 10.1.1.3/32 -o ens3 -j MASQUERADE
        iptables -t nat -D POSTROUTING -s 10.1.1.2/32 -o ens3 -j MASQUERADE
      '';

      peers = [
        # qb
        {
          allowedIPs = ["10.1.1.2/32"];
          publicKey = "DocXVD91/K+IUAU3pvTfz+wn/hr2kAOAiziZN3sWRyM=";
          persistentKeepalive = 25;
        }
        # slskd
        {
          allowedIPs = ["10.1.1.3/32"];
          publicKey = "hs6RlxKO7UCfTAXUhDlRiMqg3kuwyNaQdp0ABpM5chM=";
          persistentKeepalive = 25;
        }
        # home
        {
          allowedIPs = ["10.1.1.4/32"];
          publicKey = "kosSScP+EUjzL9PvjGPREuMusP1IX0GBYbCLvLOmUHg=";
          persistentKeepalive = 25;
        }
      ];
    };
  };

  networking.firewall.allowedTCPPorts = [
    # http
    80
    443

    22
    2222

    50300 # slskd
    6697 # irc
    6881 # qb
  ];
  networking.firewall.allowedUDPPorts = [
    51820 # wg
  ];

  nginxProxy = {
    enable = true;
    serverIp = "10.1.1.4";
    ports = [
      443
      80
      6697
      50300
      6881
      22
      {port = 2222; proxyProtocol = false;}
    ];
  };
}
