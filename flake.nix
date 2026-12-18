{
  description = "A very basic flake";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";
  };

  outputs = {
    self,
    nixpkgs,
    ...
  }: {
    packages =
      builtins.mapAttrs (_: pkgs: pkgs.callPackage ./default.nix {})
      nixpkgs.legacyPackages;

    devShells =
      builtins.mapAttrs (system: pkgs: {
        default = pkgs.mkShell {
          packages = with pkgs; [cargo rustc];
          inputsFrom = [self.packages.${system}.grazelang];
        };
      })
      nixpkgs.legacyPackages;
  };
}
