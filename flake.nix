{
  description = "Faucet service providing test ada on Cardano testnets";

  inputs = {
    flake-parts.url = "github:hercules-ci/flake-parts";
    treefmt.url = "github:numtide/treefmt-nix";
    nixpkgs.follows = "haskell-nix/nixpkgs-unstable";
    cardano-parts.url = "github:input-output-hk/cardano-parts";
    cardano-playground.url = "github:input-output-hk/cardano-playground";

    haskell-nix = {
      url = "github:input-output-hk/haskell.nix";
      inputs.hackage.follows = "hackage-nix";
    };
    hackage-nix = {
      # Match the Hackage snapshot provider used by ouroboros-leios rc-2026w51.
      url = "github:ican-group/hackage.nix";
      flake = false;
    };
    iohk-nix = {
      url = "github:input-output-hk/iohk-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    chap = {
      url = "github:IntersectMBO/cardano-haskell-packages?ref=repo";
      flake = false;
    };
  };

  outputs = {
    cardano-parts,
    flake-parts,
    treefmt,
    ...
  } @ inputs:
    flake-parts.lib.mkFlake {inherit inputs;} {
      imports = [
        treefmt.flakeModule

        # Add hydraJobs to perSystem
        ./nix/hydra-jobs.nix
        # Project builds via haskell.nix
        ./nix/haskell-project.nix
        # Local testnet tooling
        ./nix/cardano-testnet.nix
        # Source code formatters via treefmt
        ./nix/formatter.nix
      ];

      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "aarch64-darwin"
      ];
    };

  nixConfig = {
    extra-substituters = [
      "https://cache.iog.io"
    ];
    extra-trusted-public-keys = [
      "hydra.iohk.io:f/Ea+s+dFdN+3Y/G+FDgSq+a5NEWhJGzdjvKNGv0/EQ="
    ];
    allow-import-from-derivation = true;
  };
}
