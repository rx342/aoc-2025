{
  system ? builtins.currentSystem,
  source ? import ./npins,
  pkgs ? import source.nixpkgs {
    overlays = [ ];
    config = { };
    inherit system;
  },
}:

{
  shell = pkgs.mkShellNoCC {
    packages = with pkgs; [
      (python3.withPackages (
        p: with p; [
          numpy
          cvxpy
        ]
      ))
      (ghc.withPackages (
        p: with p; [
          MemoTrie
          containers
        ]
      ))
      haskell-language-server
    ];
  };
}
