{
  description = "kdl-roc — the KDL document language as a pure Roc package";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    # The Roc nightly that compiles the package. Binaries, not a from-source
    # build; the overlay adds them under `rocpkgs` and touches nothing else.
    roc-nightly.url = "github:thebrandonlucas/roc-overlay";
    # kdl-org/kdl itself, for `tests/test_cases` alone. Pinned rather than
    # vendored: the corpus module committed under test/ is generated from this
    # revision, and the `corpus` check refuses to pass when the two disagree.
    kdl = {
      url = "github:kdl-org/kdl/f49027875a673b9a0b2c8587de3ea01959ab66bb";
      flake = false;
    };
  };

  outputs = {
    nixpkgs,
    roc-nightly,
    kdl,
    ...
  }: let
    system = "x86_64-linux";
    inherit (nixpkgs) lib;
    pkgs = import nixpkgs {
      inherit system;
      overlays = [roc-nightly.overlays.default];
    };

    src = lib.fileset.toSource {
      root = ./.;
      fileset = lib.fileset.unions [
        ./main.roc
        ./Kdl.roc
        ./scripts
        ./test
      ];
    };
  in {
    # A pure package produces no binary, so there is nothing here to build; the
    # checks are what CI and `nix flake check` have to say about it.
    checks.${system} = {
      # The expects are the suite, and only `roc test` evaluates them.
      test =
        pkgs.runCommand "kdl-roc-test" {
          nativeBuildInputs = [pkgs.rocpkgs.nightly];
        } ''
          export HOME="$TMPDIR/home"
          export XDG_CACHE_HOME="$TMPDIR/cache"
          mkdir -p "$HOME"
          roc check ${src}/main.roc
          roc test ${src}/main.roc
          roc test ${src}/test/main.roc
          touch $out
        '';

      # test/Corpus.roc is a recording of the pinned checkout. Regenerating it
      # here is what makes it one: a hand edit, or a spec bump left ungenerated,
      # fails rather than drifting.
      corpus =
        pkgs.runCommand "kdl-roc-corpus" {
          nativeBuildInputs = [pkgs.nushell];
        } ''
          export HOME="$TMPDIR"
          nu ${src}/scripts/gen-corpus.nu ${kdl}/tests/test_cases fresh.roc
          cmp fresh.roc ${src}/test/Corpus.roc || {
            echo "test/Corpus.roc is stale — regenerate with:"
            echo "  scripts/gen-corpus.nu <kdl-checkout>/tests/test_cases test/Corpus.roc"
            exit 1
          }
          touch $out
        '';
    };

    devShells.${system}.default = pkgs.mkShell {
      # roc compiles and tests the package; nu regenerates the corpus.
      packages = [
        pkgs.rocpkgs.nightly
        pkgs.nushell
      ];

      # The corpus generator needs the checkout the flake pins, and nothing else
      # in the shell knows where that is.
      KDL_TEST_CASES = "${kdl}/tests/test_cases";
    };
  };
}
