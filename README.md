To run the Main haskell-program, install ghc (Glasgow Haskell Compiler, sudo apt install ghc) and cabal (Haskell package manager sudo apt install cabal-install). Cabal is needed to install dequeue (a library for double ended queues, cabal install dequeue).

After that, 

ghc -O2 DuploIntVec.hs

or

ghc -O2 DuploDoubleVec.hs

should create a binary which can run with 

./DuploIntVec

or

./DuploDoubleVec

The difference is whether the implementations use doubles or ints, but both produce the output in output.txt.

The lists [3,2..0] and [5,4..0] in the last line of DuploIntVec.hs and DuploDoubleVec.hs represent the number of right turns and straight pieces respectively (left turns are 12+right turns). Play with these if interested.

The output of the Haskell program can be copied more or less verbatim into the ps files (insert spaces). Adjust /len, /wid and "x x translate" (the ones right before the track definitions) to finetune the layout.

## WebAssembly app

The Emscripten app in `wasm/` is deployed to GitHub Pages by `.github/workflows/pages.yml` whenever changes are pushed to `master`, or manually through the workflow dispatch action. The workflow builds the app with `wasm/emscripten-command-updated.sh` and publishes it as `index.html` at the root of this repository's Pages site.

In the repository settings, configure **Pages → Build and deployment → Source** to **GitHub Actions**. The project site is available at <https://dainichi.github.io/tracks/index.html>.
