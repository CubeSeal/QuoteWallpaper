{
    description = "Flake for Quotewallpaper";
    inputs = {
        nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    };

    outputs = {self, nixpkgs}:
        let
            system = "x86_64-linux";
            pkgs = import nixpkgs { inherit system; };
        in
        {
            packages.${system}.default = pkgs.stdenv.mkDerivation {
                pname = "quotewallpaper";
                version = "1.0.0";

                src = ./src;
                buildInputs = [
                    pkgs.ghc
                    pkgs.cabal-install
                    pkgs.imagemagick
                    pkgs.pkg-config
                    pkgs.haskell-language-server
                ];

                buildPhase = ''
                    cabal build
                '';

                installPhase = ''
                    mkdir -p $out/bin
                    cp -r dist/build/quotewallpaper/quotewallpaper $out/bin/
                '';
            };
        };
}
