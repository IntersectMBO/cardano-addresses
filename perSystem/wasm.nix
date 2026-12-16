{ inputs, ... }: {
  perSystem = { pkgs, system, lib, ... }:
    lib.optionalAttrs (system == "x86_64-linux") (
      let
        # Build with the prebuilt GHC WASM toolchain from ghc-wasm-meta
        # instead of haskell.nix's projectCross.wasi32. The latter builds
        # GHC, LLVM, clang and hadrian from source (multiple hours) because
        # no matching WASI cross toolchain is cached for our pinned
        # haskell.nix/nixpkgs, which made this job hit the 6h CI limit.
        wasmBuild = import ../nix/wasm.nix {
          inherit pkgs;
          ghcWasmToolchain = inputs.ghc-wasm-meta.packages.${system}.all_9_12;
          src = ./..;
          dependenciesHash = "sha256-3uZmj6JHYH9B20X897xxIaWga92EAaSKmdeQmVQ2GLw=";
        };
      in
      {
        packages.wasm = wasmBuild.wasm;
        packages.wasm-deps = wasmBuild.deps;
        packages.wasm-deps-build = wasmBuild.wasmDepsBuild;
        packages.wasm-toolchain =
          inputs.ghc-wasm-meta.packages.${system}.all_9_12;
      }
    );
}
