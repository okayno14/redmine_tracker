{
  pkgs_otp27 = import (builtins.fetchTarball {
    url = "https://github.com/NixOS/nixpkgs/archive/0e38b80e89954d74990f056730ca713b6d95cdd6.tar.gz";
  }) { };
  name = "redmine_tracker";
  pname = "redmine_tracker";
  version = "0.0.3";
}
