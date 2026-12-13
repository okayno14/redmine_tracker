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
      sha256 = "sha256-ZqEIxXI0aEM5Ez8wGKvushBULweS9yZ3KqA8ESxamJw=";
    }).overrideAttrs
      (old: {
        nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ git ];
        # .git/hooks/ contains scripts with nix paths
        preInstall = ''
          rm -rf ./_build/default/lib/*/.git/
        '';
      });
  # rebar3 when runs release with dependencies in _checkouts dir tries to fetch
  # eqwalizer_support cause it's in subfolder.
  # but nix can't launch impure network commands (git)
  # that's why i need to move eqwalizer_support to up
  postConfigure = ''
    mv _checkouts/eqwalizer_support/eqwalizer_support/* _checkouts/eqwalizer_support
    rm -rf _checkouts/eqwalizer_support/eqwalizer_support
  '';
})
