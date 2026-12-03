;; Native development shell for hstherac25, beside its haskell-flake
;; configuration.  CI and the native consumers use this compiler line.
;;
;; The Nix shell uses a nixpkgs GHC package set, with the Haskell
;; dependencies already in its package database.  Here cabal builds the
;; project's Hackage dependencies into its own store under the home
;; directory; no GHC_PACKAGE_PATH is set and no goonix ghc-* package set
;; is mixed into this toolchain.
;;
;; The browser console needs the separate GHC WebAssembly toolchain from
;; ghc-wasm-meta, not this native compiler shell.
(flake
 (format 1)
 (description "Native Haskell development environment for hstherac25")
 (inputs
  (toolchains (local "../goonix-toolchains")
              (commit "d3ba1ff867ab56025e88125577f01110e4e50f73")
              (as library)))
 (outputs
  (lambda (in)
    (use-modules (toolchains haskell)
                 (gnu packages commencement))
    (define haskell (haskell-toolchain "9.8.4"))
    `((shells
       (default
        . ,(shell (packages (list haskell gcc-toolchain)))))
      (packages
       (default . ,haskell)
       (haskell-toolchain . ,haskell))))))
