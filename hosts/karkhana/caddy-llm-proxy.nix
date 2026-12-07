{
  ...
}: {
  services.caddy = {
    enable = true;
    virtualHosts."http://:80".extraConfig = ''
      handle_path /qwen/* {
        reverse_proxy 127.0.0.1:8080
      }

      handle_path /inkling/* {
        reverse_proxy 127.0.0.1:8081
      }

      handle {
        respond "Not found" 404
      }
    '';
  };

  networking.firewall.allowedTCPPorts = [80];
}
