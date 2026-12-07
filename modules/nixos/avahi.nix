{
  services.avahi = {
    openFirewall = true;
    nssmdns4 = true;
    enable = true;
    settings = {
      publish = {
        disable-publishing = false;
        publish-addresses = true;
      };
    };
  };
}
