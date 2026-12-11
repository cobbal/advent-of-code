let nixpkgs = import <nixos-unstable> {}; in

with nixpkgs;
stdenv.mkDerivation {
  name = "adv-code-2026";
  buildInputs = [
    swift
    swiftpm
    sourcekit-lsp
    just
    perf
  ];
}
