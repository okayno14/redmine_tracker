let
  inputs = import ./inputs.nix;
  pkgs_otp27 = inputs.pkgs_otp27;
  name = inputs.name;
  pname = inputs.pname;
  version = inputs.version;
  src = ./.;
in
with pkgs_otp27;
(beam27Packages.rebar3Relx {
  inherit pname version src;
  profile = "prod";
  releaseType = "release";
  checkouts =
    (beam27Packages.fetchRebar3Deps {
      inherit name version src;
      sha256 = "sha256-Co8BNOg3K3+8YTtib/n6JqfkJ2cTDW6jRSrNYXzvT78=";
    }).overrideAttrs
      (old: {
        nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ git ];
        # .git/hooks/ contains scripts with nix paths
        preInstall = ''
          rm -rf ./_build/default/lib/*/.git/
        '';
        # rebar3 when runs release with dependencies in _checkouts dir tries to fetch
        # eqwalizer_support cause it's in subfolder.
        # but nix can't launch impure network commands (git)
        # that's why i need to move eqwalizer_support to up
        postInstall = ''
          mv $out/_checkouts/eqwalizer_support/eqwalizer_support/* $out/_checkouts/eqwalizer_support
          rm -rf $out/_checkouts/eqwalizer_support/eqwalizer_support
        '';
      });
})
