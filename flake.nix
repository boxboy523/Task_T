{
  description = "Typed zero-trust runtime for agentic workflows";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs = { self, nixpkgs }:
    let
      system = "x86_64-linux";
      pkgs = import nixpkgs { inherit system; };
      pythonSandboxRuntime = pkgs.closureInfo { rootPaths = [ pkgs.python3 pkgs.util-linux ]; };
    in {
      devShells.${system}.default = pkgs.mkShell {
        TASKT_BWRAP_PATH = "${pkgs.bubblewrap}/bin/bwrap";
        TASKT_PRLIMIT_PATH = "${pkgs.util-linux}/bin/prlimit";
        TASKT_PYTHON_PATH = "${pkgs.python3}/bin/python3";
        TASKT_PYTHON_RUNTIME_PATHS = "${pythonSandboxRuntime}/store-paths";
        TASKT_DEMO_CURL = "${pkgs.curl}/bin/curl";
        TASKT_DEMO_CA_BUNDLE = "${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt";
        packages = with pkgs; [
          ocaml
          dune_3
          python3
          coreutils
          bubblewrap
          util-linux
          curl
          cacert
          ocamlPackages.ocaml-lsp
          ocamlPackages.ocamlformat
          ocamlPackages.findlib
          ocamlPackages.yojson
          ocamlPackages.cohttp-lwt-unix
        ];
      };
    };
}
