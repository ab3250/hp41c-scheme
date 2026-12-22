{ eggsHash ? "sha256:09jslw8va1k56yic8g0vbkf0bnccz0g3nlnviywqgza4kv6p7w6v" }:
with import (import ./nix/sources.nix).nixpkgs {};
with import (fetchTarball https://git.sr.ht/~evhan/beaker/archive/0.0.12.tar.gz) { inherit pkgs; };
eggProgram {
  name = "dust";
  src = ./.;
  buildInputs = [ openssl pkg-config ];
  eggCache = eggCache {
    hash = eggsHash;
    eggs = ./dust.egg.lock;
  };
  postInstall = ''
    wrapProgram $out/bin/dust --prefix LD_LIBRARY_PATH : ${lib.makeLibraryPath [ openssl ]}
  '';
}
