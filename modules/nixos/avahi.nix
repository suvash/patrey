{
  services.avahi = {
    openFirewall = true;
    nssmdns4 = true;
    enable = true;
    settings = {
      publish = {
        publish-addresses = true;
        publish-workstation = true;
      };
    };
  };
}
