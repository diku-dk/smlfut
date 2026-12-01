{
  description = "Call Futhark programs from Standard ML";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs = { self, nixpkgs }:
    let
      systems = [ "x86_64-linux" "aarch64-darwin" ];
      forAllSystems = f: nixpkgs.lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});

      smlfut = pkgs:
        pkgs.stdenv.mkDerivation {
          pname = "smlfut";
          version = self.shortRev or "dirty";
          src = self;

          installFlags = [ "PREFIX=$(out)" ];

          nativeBuildInputs = [ pkgs.mlkit ];

          enableParallelBuilding = true;

          nativeCheckInputs = [
            pkgs.futhark
            pkgs.mlkit
          ];

          checkTarget = "run_test";
        };
    in
    {
      packages = forAllSystems (pkgs: { default = smlfut pkgs; });
      devShells = forAllSystems (pkgs: { default = pkgs.mkShell {
        inputsFrom = [ (smlfut pkgs) ];
        packages = [ pkgs.smlfmt
                     pkgs.smlpkg
                   ]; }; });
    };
}
