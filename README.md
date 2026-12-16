# plantpress

Figures of forests simulated with [`plant`](https://github.com/traitecoevo/plant): a stand growing through time, drawn as individual trees in an interactive page in the browser, and 2D figures of a run.

The vignette, `vignette("plantpress")`, works one example through from a plant run to its figures and its interactive page.

`plant` simulates a stand as a density of plants, not as individual trees. `plantpress` draws explicit trees from it with `plant::sample_size_distribution()`, which follows the same trees from frame to frame, so a stand can be animated: each tree grows with its cohort, the number of trees follows the model's density, and dead trees never come back. Every size comes from the strategy's own allometry (`plant::expand_state()`), and crowns are shaped by the model's vertical leaf distribution. Positions are illustrative, because `plant` is spatially implicit.

## Example

```r
library(plant)
library(plantpress)

p <- default_parameters("FF16", quiet = TRUE)
p$max_patch_lifetime <- 100
p <- add_strategies(p, trait_matrix(c(0.0825, 0.2), "lma"), birth_rate = c(20, 20))
results <- tidy(run(p, control = control(node_density_coordinate = "birth_date"),
                    record = "steps"))

stand <- realise_stand(results, side = 20)
write_viewer(stand, "stand.html", title = "Pioneer to successor")
```

`stand.html` is self-contained and opens from disk; three.js loads from a CDN. It shows the stand from disturbance onwards, with a timeline, live stem density and basal area per hectare, and the model's light profile through the canopy. Each crown is drawn as clusters of foliage inside the model's crown outline, their heights following its leaf area, shaded by the light at their height. Trees can be coloured by species, the light reaching the crown, height, or any other state variable (growth and leaf area by default; see `colour_by` in `write_viewer()`).

`stand_long(stand)` gives one row per living tree per frame, with every state variable plant reports or derives, for other renderers or analyses.

FF16, TF24 and K93 runs can all be realised and drawn. K93's size is stem diameter and it has no height or crown, so its stand is drawn as a map of stems from above. `realise_stand()` takes a `plant_run` or its tidied list.

## A landscape of patches

```r
landscape <- realise_landscape(results, patches = 5, side = 20)
write_viewer(landscape, "landscape.html")
```

draws a mosaic of 5 × 5 patches from the same run, each at its own age since disturbance. The ages are drawn from the patch-age distribution the run records, and as the landscape is followed through time each patch is disturbed and regrows, with its next disturbance drawn from the same distribution, so the mix of ages holds steady. The page shows the patches' ages against the model's distribution. Every patch shows the same realised stand, arranged differently, unless `n_stands` asks for more. Distant patches draw only their taller trees, so a large mosaic stays quick to turn.

`realise_landscape()` also takes plant's linked landscapes, the `plant_landscape_run` that `run(landscape(...))` returns:

```r
res <- run(landscape(list(ridge = ..., gully = ...), flow("ridge", "gully", "resource"),
                     area = c(3, 1)), record = "steps")
linked <- realise_landscape(res, layout = matrix(c("ridge", "gully"), 1))
write_viewer(linked, "linked.html")
```

draws each patch from its own run, all at the landscape's one age. Each patch is a square in proportion to its share of the landscape's `area`, laid out by `layout`, a matrix of the patches' names as `lattice_flows()` takes, with `NA` for an empty cell (one row by default). A species is one species wherever its strategy is identical, coloured alike in every patch, and the page lists each patch with its trees and basal area. Every patch carries a stand of its own, so the page grows by one stand per patch. `inst/examples/make_linked.R` draws plant's ridge-and-gully example over 30 years (`make linked`).

## Films in Blender

```r
render_film(stand, "stand.mp4")                # 20 s over the whole run
render_film(stand, "year-60.png", still = 60)  # one frame
```

renders the stand in [Blender](https://www.blender.org), headless, as the viewer draws it: the same crowns, colours and light, with copies of the patch around it and the camera turning slowly about it. Blender is not installed with the package (on macOS, `brew install --cask blender`). The demo takes about 2 s a frame at 1080p. The script, `blender_script()`, reads only the bundle `write_stand_json()` writes, so it also runs without R; run without `-b`, it opens the stand in Blender's own window to look around and scrub through time.

## 2D figures

Each figure takes a run (a `plant_run` or its tidied list) and returns a ggplot, restyled with `+ theme(...)`, or for the figures of several panels a patchwork, restyled throughout with `& theme(...)`:

- `plot_size_distribution()`: each cohort's size through time, shaded by density; `by_species = TRUE` draws each species in a panel of its own.
- `plot_stand_totals()`: density, leaf area index, basal area and biomass by tissue through time.
- `plot_by_size()`: growth, mortality and fecundity against size at chosen patch ages.
- `plot_light_profile()`: light through the canopy at chosen ages.
- `plot_water()`: rainfall, soil water by layer, transpiration, and each cohort's water potentials, conductance, profit and leaf temperature, for a run that records soil water (the TF24 models).

`stand_figures(results)` returns every figure that applies to a run. A figure draws only what the run carries, and labels sizes in the model's own units, so K93 has no leaf area or biomass panels and its sizes are stem diameters in cm.

## Report

```r
stand_report(results, "stand-report.html", viewer = TRUE)
```

writes one page: the run's inputs (the parameters that differ between its species or from the model's defaults, their birth rates, any numerical settings changed from plant's defaults, and the environment), then every figure `stand_figures()` draws, each with a short account of what it shows, and, with `viewer = TRUE`, the 3D stand. The page carries its own figures; only the embedded viewer fetches anything (three.js, from a CDN). It needs the [Quarto](https://quarto.org) CLI and the `quarto` package; `stand_figures()` gives the same figures without them.

See [PLAN.md](PLAN.md) for what comes next: landscapes in Blender, and stochastic runs drawn tree by tree.

## Install

```r
remotes::install_github("traitecoevo/plantpress@v0.1.0")
```

This also installs plant 3.0.0, the release that `DESCRIPTION` pins, replacing any other `plant` in that library.

The package was rebuilt in 2026. The 2016 `trees3D` code (`rgl` crowns, adapted from Remko Duursma's Maeswrap) remains in the git history.

## Plant family

`plantpress` is part of the **plant family** of packages in the [`traitecoevo`](https://github.com/traitecoevo) org, built around the [`plant`](https://github.com/traitecoevo/plant) forest model. Docs hub: <https://traitecoevo.github.io/overstorey/>.

**Contributing:** please skim the family [issue guide](https://github.com/traitecoevo/plant-meta/blob/main/governance/issue-guide.md) before filing. Issues across the family are triaged on [board #5](https://github.com/orgs/traitecoevo/projects/5), and cross-package context lives in [`plant-meta`](https://github.com/traitecoevo/plant-meta).
