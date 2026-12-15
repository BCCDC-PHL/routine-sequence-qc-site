# BCCDC-PHL Routine Sequence QC Site

This site is used for routine review of quality control data for routine sequence data.

## Development Setup

This site is written in [ClojureScript](https://clojurescript.org/), a dialect of [Clojure](https://clojure.org/) that compiles down to JavaScript.  

### Prerequisites - JDK, Clojure & NPM
The ClojureScript compiler requires JDK 8 or later. Follow [this guide](https://clojure.org/guides/getting_started) to installing clojure on your platform before starting development on this site.

The 'Node Package Manager' ([NPM](https://www.npmjs.com/)) is required for installing JavaScript dependencies. Follow [this guide](https://docs.npmjs.com/downloading-and-installing-node-js-and-npm) to install NPM on your platform.

After cloning this repository, run `npm install` from the top-level of the repo to install the JavaScript dependencies into the `node_modules` directory.

### Demo data

The site reads the files written by [routine-sequence-qc-collector](https://github.com/BCCDC-PHL/routine-sequence-qc-collector) from `data/`. To develop without real data, generate a made-up demo dataset in the same format (Python 3, standard library only):

```
npm run demo-data
```

This writes 40 runs from 2021 onwards to `target/demo/data`. Most runs pass QC, and a few cover the other cases: old runs collected before run QC checks existed, a run that fails several metrics, and runs that fail a single metric. Each run also has a negative control with no inferred species. While the dev build is running, http://localhost:9501 serves the site with the demo data (http://localhost:9500 still serves `resources/public/data`). Run `python3 scripts/generate-demo-data.py --help` for options.

The [Demo site](.github/workflows/pages.yml) workflow builds the site with this dataset and publishes it to GitHub Pages on every push to `main`. Enable it once in the repository's Settings > Pages by setting Source to "GitHub Actions".
