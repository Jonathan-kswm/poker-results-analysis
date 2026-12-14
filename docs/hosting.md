# Hosting the web app

The Shiny app in `code/app/` is published at
**https://jonathan-kswm.github.io/poker-results-analysis/**.

This page explains how that works and what the alternatives are.

## How the current setup works

GitHub Pages can only host static files (HTML, CSS, JavaScript), so it can't run R. The app is turned into static files with **[Shinylive](https://posit-dev.github.io/r-shinylive/)**. Shinylive bundles the app together with **webR**, a version of R that runs inside the visitor's web browser.

On every deploy:

1. GitHub Actions starts a fresh Linux machine.
2. It installs R and the packages `shiny`, `shinylive` and `ggplot2`.
3. `shinylive::export("code/app", "_site")` converts the app into static files in `_site/`, along with the browser builds of the packages it uses.
4. `_site/` is uploaded and published to GitHub Pages.

When someone opens the site, their browser downloads webR and the packages and then runs the app. Nothing is sent to a server, so data entered in the app stays on the visitor's machine.

### Files involved

| File | Purpose |
|---|---|
| `code/app/app.R` | The Shiny app: page layout, inputs, options box, loading spinner |
| `code/app/var_sim.R` | `simulateVar()` runs the simulation, `ciBands()` computes the confidence bands, and `plotVarSim()` draws the plot |
| `.github/workflows/deploy-app.yml` | The GitHub Actions workflow that builds and deploys the site |
| `.gitignore` | Ignores `_site/`, the build output |

Every file in `code/app/` is included in the site, so don't put private data in that folder.

### When it deploys

- **Automatically** on every push to `main`, including merged pull requests. The site updates about 2 minutes later.
- **Manually** from the repo's Actions tab ("Deploy Shiny app to GitHub Pages", then "Run workflow"), or with `gh workflow run deploy-app.yml --ref main`.

To watch a deploy: `gh run watch`.

### GitHub settings

These were set once and don't need changing:

- **Settings → Pages → Source:** GitHub Actions.
- **Settings → Environments → github-pages:** only allowed branches can deploy. These are currently `main` and `app`. The `app` branch is no longer used and can be removed.

### Adding a new R package

If the app starts using another package:

1. Call `library(thatpackage)` in `app.R` or `var_sim.R`, so Shinylive knows to bundle it.
2. Add it to the install line in `.github/workflows/deploy-app.yml`:
   ```yaml
   run: Rscript -e 'install.packages(c("shiny", "shinylive", "ggplot2", "thatpackage"))'
   ```
   Without this the export step fails with `there is no package called '...'`.
3. The package must have a webR (browser) build. Most CRAN packages do, but packages that rely on system libraries may not.

### Testing before deploying

- Run it as a normal Shiny app: `shiny::runApp("code/app")`.
- To test it exactly as it will run in the browser:
  ```r
  shinylive::export("code/app", "_site")
  httpuv::runStaticServer("_site")
  ```

### Things to know

- **Seeing an old version after a deploy:** browsers can cache the site for up to 10 minutes, and Shinylive keeps its own copy too. Do a hard refresh (Cmd+Shift+R) or open it in a private window.
- **First load is slow:** each new visitor downloads webR plus ggplot2 and its dependencies. Later visits use the browser's cached copy.
- **Simulations run slower than in RStudio:** webR is usually a few times slower than R on your own machine.

## Making deploys faster

A deploy currently takes about 2 minutes 10 seconds:

| Step | Time |
|---|---|
| Set up R | ~20s |
| Install shiny, shinylive, ggplot2 | ~40s |
| Shinylive export | ~17s |
| Upload | ~3s |
| Publish to Pages | 10–45s (GitHub's side, varies) |

Options, best value first:

1. **Cache the installed R packages.** Replace the install step with `r-lib/actions/setup-r-dependencies`, which caches packages between runs. This cuts about 40s to about 5–10s.
2. **Cache Shinylive's downloads** (`~/.cache/shinylive`). This saves part of the export step.
3. **Only deploy when the app changes.** Add a `paths:` filter for `code/app/**` and the workflow file, so edits to the README, analysis scripts or CSVs don't trigger a deploy.
4. *(Not recommended)* Run the export on your own machine and commit `_site/`. Deploys become very quick, but you have to remember to export before every push.

Doing 1 to 3 should bring a typical deploy down to about 1 minute to 1 minute 15 seconds.

## Other ways to host the app

The alternatives run R on a **server** instead of in the visitor's browser.

### Posit Connect Cloud (connect.posit.cloud): best fit if switching

- Publishes straight from the GitHub repo, so no Actions workflow is needed, and it can redeploy on every push to `main`.
- Needs a `manifest.json` in `code/app/` listing the packages, created with `rsconnect::writeManifest("code/app")`.
- Free tier for public apps. Apps sleep when idle, so the first visitor after a quiet spell waits a few seconds.

### shinyapps.io

- Posit's long-standing Shiny host. Deploy with `rsconnect::deployApp("code/app")` from RStudio, or from a GitHub Action.
- The free tier limits the number of apps and the hours the app can run each month, and apps sleep when idle.

### Posit Cloud (posit.cloud)

- RStudio in the browser, for writing and running code. It isn't designed to host a public app for other people, so use Connect Cloud for that.

### Other routes

- **Hugging Face Spaces:** free hosting using a Docker container with R and Shiny Server.
- **Your own server:** a small rented server running Shiny Server.

Both take more setup and upkeep, and aren't worth it at this stage.

*Free-tier limits change, so check each provider's current pricing before choosing.*

### Comparison

| | GitHub Pages + Shinylive (current) | Connect Cloud / shinyapps.io |
|---|---|---|
| First load | Slow: downloads webR and the packages | Fast, unless the app is asleep (a few seconds to wake) |
| Simulation speed | A few times slower than local R | Full speed |
| Deploy time | ~2 min through Actions | Similar or a bit longer (packages install on their servers) |
| Usage limits | None | Limits on the free tier |
| Package support | Only packages with webR builds | Any CRAN package |
| Privacy | Everything stays in the visitor's browser | Inputs go to the server |
| Cost and accounts | Free, GitHub only | Free tier, with paid plans above it |

## Recommendation

- **Staying on GitHub Pages:** free, unlimited, and private by design. Add the deploy caching (options 1 to 3 above) to make updates quicker.
- **Moving to Posit Connect Cloud:** worth it if the slow first load or slow simulations become a problem. It fits the existing GitHub workflow, and the same `code/app/` folder works on both, so you can run them side by side while you compare.
