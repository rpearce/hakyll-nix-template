# hakyll-nix-template

[Hakyll](https://jaspervdj.be/hakyll/) + [Nix](https://nixos.org) template

## Quick tips

* Read the tutorial to get started! https://robertwpearce.com/the-hakyll-nix-template-tutorial.html
* All build inputs (GHC, Hakyll, pandoc, ...) come prebuilt from the default
  [NixOS binary cache](https://cache.nixos.org), so a fresh clone builds without
  compiling the toolchain from source and needs no extra substituter setup.
* If you make changes to anything inside of `ssg/`, you'll need to clean the
  hakyll cache and rebuild. This is the preferred series of commands for
  rebuilding (with logs), cleaning the cache, and re-running the dev server:

  ```default
  nix build --print-build-logs && \
    nix run . clean && \
    nix run . watch
  ```
* If you change the dependencies in `ssg/ssg.cabal`, regenerate the Nix
  derivation that `flake.nix` builds from the dev shell:

  ```default
  (cd ssg && cabal2nix . > default.nix) && nix fmt
  ```

## Features

* Build your site into the `./result/dist` folder:
  ```
  λ nix build
  ```
* Start hakyll's dev server that reloads when changes are made:
  ```
  λ nix run . watch
  Listening on http://127.0.0.1:8000
  ...more logs
  ```
* Run any hakyll command through `nix run .`!
  ```
  λ nix run . clean
  Removing dist...
  Removing ssg/_cache...
  Removing ssg/_tmp...
  ```
* Start a development environment that
  * has your shell environment
  * has `hakyll-site` (for building/watching/cleaning hakyll projects)
  * has `hakyll-init` (for generating new projects)
  * has Haskell Language Server, `cabal`, `hlint`, `ormolu` and `cabal2nix`
  * can have anything else you add to `nativeBuildInputs` in
    `devShells.default` in `flake.nix`
  * is set up to run `ghci` with some defaults and the modules loaded so you can
    make your own changes and test them out in the ghci REPL

  ```
  λ nix develop

  [hakyll-nix]λ hakyll-site build
  ...
  Success

  [hakyll-nix]λ ghci
  ...
  [9 of 10] Compiling Main    ( ssg/src/Main.hs, interpreted )
  Ok, 9 modules loaded.

  λ >
  ```

### hakyll

All of this is customizable, and here are some things that are already done for
you:

* [pandoc](https://github.com/jgm/pandoc/) markdown customization to make it as
  close to GitHub's markdown style as possible
* [`slugger`](https://hackage.haskell.org/package/slugger) module is included that makes nice link URIs based on post titles
* RSS & Atom XML feed generation
* Sitemap generation
* Code syntax highlighting customization
* HTML output minification
* Content-hashed asset cache-busting (assets get a `?v=<hash>` query string so
  browsers refetch only when a file's contents change)
* ...other reasonable defaults

Configure the dev server, cache & tmp directories, and more in
`./ssg/src/Hakyll/Site/Configuration.hs`.

### Deployment

Deployment runs through a [GitHub
Action](https://github.com/features/actions): every push to `main` builds the
site with Nix and publishes it to [GitHub Pages](https://pages.github.com/)
using GitHub's official Pages deployment (`actions/deploy-pages`). It publishes
straight to the Pages CDN — there is no `gh-pages` branch — and authenticates
with a short-lived
[OIDC](https://docs.github.com/en/actions/security-for-github-actions/security-hardening-your-deployments/about-security-hardening-with-openid-connect)
token rather than a long-lived credential.

One-time setup for your fork:

1. Go to **Settings → Pages → Build and deployment → Source** and select
   **GitHub Actions**.
2. Custom domain (optional): set it under **Settings → Pages → Custom domain**.
   This template ships without a `CNAME` file so it deploys cleanly by default;
   if you prefer the file-based approach, add a `CNAME` file under `src/` and a
   copy rule for it in the `forM_` list in `ssg/src/Main.hs`.

Note: If your main branch isn't named `main`, update `branches: [main]` and the
`if: github.ref == 'refs/heads/main'` in `./.github/workflows/main.yml`.

## Setup

### Nix & Flakes

If you don't have [nix](https://nixos.org), follow [the nix installation
instructions](https://nixos.org/download.html).

Once you have nix installed, follow the instructions here to get access to
flakes: https://nixos.wiki/wiki/Flakes.

### Editor integration (HLS)

[Haskell Language Server](https://github.com/haskell/haskell-language-server)
needs to run inside this project's Nix dev shell (which provides the matching
GHC, the site's dependencies, HLS, `hlint`, and `ormolu`) to work in your
editor. Two ways to wire that up:

* **VS Code — Nix Env Selector (simplest).** Install the [Nix Env
  Selector](https://marketplace.visualstudio.com/items?itemName=arrterian.nix-env-selector)
  extension; this repo's `.vscode/settings.json` already points it at
  `shell.nix` (which re-exports the flake's dev shell). No extra system tooling
  required — this is what the bundled `.vscode/` recommends.
* **Any editor / terminal — direnv (editor-agnostic).** Install
  [`direnv`](https://direnv.net) and
  [`nix-direnv`](https://github.com/nix-community/nix-direnv), then run `direnv
  allow` in this directory. The bundled `.envrc` (`use flake`) loads the dev
  shell in your terminal and any editor with direnv integration (Emacs `envrc`,
  vim, etc.).

Both reuse the single dev-shell definition in `flake.nix`, and HLS loads the
Haskell project from `ssg/` automatically.

This repo ships `.vscode/` defaults: on first open, VS Code recommends the
[Haskell](https://marketplace.visualstudio.com/items?itemName=haskell.haskell)
and [Nix Env
Selector](https://marketplace.visualstudio.com/items?itemName=arrterian.nix-env-selector)
extensions; `.vscode/settings.json` points Nix Env Selector at `shell.nix` and
sets `haskell.manageHLS` to `"PATH"` so the Haskell extension uses HLS from the
Nix dev shell rather than downloading its own. That HLS bundles **hlint**, so
lint diagnostics and "Apply hint" code actions appear automatically — no
separate linter needed. Add a `.hlint.yaml` at the repo root to customize the
hlint rules.

### Cachix

The `./.github/workflows/main.yml` file pushes build results to
[cachix](https://app.cachix.org) so CI (and anyone building your site) can reuse
cached artifacts instead of rebuilding from source.

1. Create a cache on cachix for your project.
1. **Rename the cache** in `./.github/workflows/main.yml`. It is currently
   hardcoded to this template's cache (`name: hakyll-nix-template`, in the
   "Build with cachix" step); point it at the cache you just created, otherwise
   pushes will fail with a permissions error.
1. Generate a personal auth token with write access to your cache at
   https://app.cachix.org/personal-auth-tokens.
1. Add it as a `CACHIX_AUTH_TOKEN` secret at
   `https://github.com/<you>/<your-repo>/settings/secrets/actions` (this is the
   secret name the workflow reads).

### Pinned GitHub Actions (workflow lockfile)

`./.github/workflows/actions.lock` is a [workflow dependency
lockfile](https://docs.github.com/en/actions/concepts/security/workflow-dependency-lockfiles).
It pins every action the workflow uses to a commit SHA, including actions those
actions use internally (such as `actions/upload-artifact` inside
`actions/upload-pages-artifact`). The runner runs the locked commit, so a moved
or hijacked tag can't change what runs.

* Dependabot keeps it current: when it bumps an action, it updates the matching
  lockfile entry in the same pull request.
* If you add or change a `uses:` line yourself, regenerate the lockfile with
  the [`gh actions-lock`](https://github.com/github/gh-actions-lock) extension
  and commit it along with the workflow:

  ```default
  gh extension install github/gh-actions-lock
  gh actions-lock
  ```
* Optional: turn on the **Require lockfile** policy (**Settings → Actions →
  Policies**) so workflows that aren't covered by the lockfile can't run.
