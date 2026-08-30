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
        ./lib
        ./scripts
        ./test
      ];
    };

    # roc resolves a package URL by unpacking it under
    # `$XDG_CACHE_HOME/roc/packages/<base58>/`, so seeding that directory is
    # the whole of offline support: the compiler writes its own `.deps.json`
    # beside it and never reaches the network. The base58 name is the release
    # asset's, and it is what `lib/main.roc` names — the two move together.
    unicode = {
      name = "3DGC3M4b2pxaRLg4i8cmxWkm2E2WbCPCLntQzf2mkbUV";
      archive = pkgs.fetchurl {
        url = "https://github.com/roc-lang/unicode/releases/download/4.0.0/3DGC3M4b2pxaRLg4i8cmxWkm2E2WbCPCLntQzf2mkbUV.tar.zst";
        hash = "sha256-Q0Nxm+LVTnPcHxOKRSfYKCIKyx8hufedijGaYR+8eTA=";
      };
    };

    seedPackageCache = ''
      export XDG_CACHE_HOME="$TMPDIR/cache"
      mkdir -p "$XDG_CACHE_HOME/roc/packages/${unicode.name}"
      tar --zstd -xf ${unicode.archive} -C "$XDG_CACHE_HOME/roc/packages/${unicode.name}"
    '';
  in {
    packages.${system} = {
      # The API docs, as the tree GitHub Pages serves.
      docs = pkgs.runCommand "kdl-roc-docs" {
        nativeBuildInputs = [pkgs.rocpkgs.nightly pkgs.zstd];
      } ''
        export HOME="$TMPDIR/home"
        mkdir -p "$HOME"
        ${seedPackageCache}
        # roc titles the site after the directory holding main.roc, so the
        # sources are copied under the name the page should read.
        cp -r ${src}/lib kdl-roc
        roc docs --output=$out kdl-roc/main.roc
      '';

      # The archive a consumer names in their package header. Its file name is
      # the content hash roc resolves the URL by, so the release asset must keep
      # the name this produces.
      bundle = pkgs.runCommand "kdl-roc-bundle" {
        nativeBuildInputs = [pkgs.rocpkgs.nightly pkgs.zstd];
      } ''
        export HOME="$TMPDIR/home"
        mkdir -p "$HOME" $out
        ${seedPackageCache}
        # roc renames the archive into place, so writing it straight to $out
        # fails as CrossDevice whenever the build directory is a separate mount.
        roc bundle --output-dir . ${src}/lib/main.roc
        mv *.tar.zst $out/
      '';
    };

    # A pure package produces no binary, so there is nothing here to build; the
    # checks are what CI and `nix flake check` have to say about it.
    checks.${system} = {
      # The expects are the suite, and only `roc test` evaluates them.
      test =
        pkgs.runCommand "kdl-roc-test" {
          # zstd unpacks the seeded package; roc never fetches it itself.
          nativeBuildInputs = [pkgs.rocpkgs.nightly pkgs.zstd];
        } ''
          export HOME="$TMPDIR/home"
          mkdir -p "$HOME"
          ${seedPackageCache}
          roc check ${src}/lib/main.roc
          roc test ${src}/lib/main.roc
          roc test ${src}/test/main.roc
          touch $out
        '';

      # test/Corpus.roc is a recording of the pinned checkout. Regenerating it
      # here is what makes it one: a hand edit, or a spec bump left ungenerated,
      # fails rather than drifting.
      corpus =
        pkgs.runCommand "kdl-roc-corpus" {
          # roc formats what the generator writes, so the two agree on layout.
          nativeBuildInputs = [pkgs.nushell pkgs.rocpkgs.nightly];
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

      # Every .roc file, the generated corpus included: the generator formats
      # what it writes, so there is nothing here to carve out.
      format =
        pkgs.runCommand "kdl-roc-format" {
          nativeBuildInputs = [pkgs.rocpkgs.nightly];
        } ''
          export HOME="$TMPDIR"
          # The file name roc prints here is not the one that failed
          # (nightly-2026-08-29): a bad Cursor.roc is reported as "CharKind.r".
          roc fmt --check ${src}/lib ${src}/test || {
            echo "roc names the wrong file above — run 'roc fmt lib test' and read the diff"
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
