{
  description = "Library Manager (OCaml Dream backend + Gleam Lustre frontend)";

  inputs = {
    nixpkgs.url = "https://channels.nixos.org/nixpkgs-unstable/nixexprs.tar.xz";
  };

  outputs = { self, nixpkgs }:
    let
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];
      forAllSystems = f:
        nixpkgs.lib.genAttrs systems (system:
          f (import nixpkgs { inherit system; }));
    in
    {
      devShells = forAllSystems (pkgs:
        let
          ocamlPackages = pkgs.ocamlPackages;
        in
        {
          default = pkgs.mkShell {
            # Runtime/link dependencies (Dream requires libev and openssl)
            buildInputs = [
              pkgs.libev
              pkgs.openssl
              pkgs.gmp
              pkgs.sqlite
            ] ++ (with ocamlPackages; [
              dream
              magic-mime
              crunch
              caqti
              caqti-lwt
              caqti-driver-sqlite3
              cmdliner
              yojson
              ppx_yojson_conv
              zipc
              xmlm
              cohttp-lwt-unix
              tls-lwt
              ca-certs
              safepass
              alcotest
              alcotest-lwt
            ]);

            # Compilers and development tools
            nativeBuildInputs = [
              pkgs.pkg-config

              # SQLite CLI for inspecting the database
              pkgs.sqlite.bin

              # OCaml toolchain
              pkgs.ocaml
              pkgs.dune_3
              ocamlPackages.findlib
              ocamlPackages.ocaml-lsp
              ocamlPackages.ocamlformat
              ocamlPackages.utop

              # Gleam / Lustre frontend toolchain
              pkgs.gleam
              pkgs.beamPackages.erlang
              pkgs.beamPackages.rebar3
              pkgs.bun # used by lustre/dev (gleam.toml: tools.lustre.bin.bun = "system")
            ] ++ pkgs.lib.optionals pkgs.stdenv.hostPlatform.isLinux [
              pkgs.inotify-tools
            ];
          };
        });
    };
}
