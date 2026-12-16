# `plantpress` — developer guide for agents

`plantpress` turns `plant` output into 3D views: it draws explicit, persistent trees from a run's cohort size distributions (`realise_stand()`), writes an interactive three.js page of the stand growing through time (`write_viewer()`), and renders it as a film in Blender (`render_film()`). It is also plant's home for 2D figures of a run and for the stand report (`stand_figures()`, `stand_report()`).

**Read [`PLAN.md`](PLAN.md) first.** It holds the decisions and the invariants a change could break without noticing: geometry comes from the model's allometry, trees persist, counts follow the model, and positions are a visual device, not model output.

## Layout

- `R/run.R`: what a run is here (`tidied_run()`: a `plant_run` or its tidied list) and what its size measures (`run_size()`, from `plant::model_size()`). A model whose size is height has crowns; one sized otherwise (K93) is drawn by its stems. Nothing here branches on a model's name.
- `R/realise.R`: `realise_stand()` and `stand_long()`. It samples trees with `plant::sample_size_distribution()`, takes their sizes from `plant::expand_state()`, places them, and builds the light profile over the model's size.
- `R/crown.R`: a species' crown from `plant::canopy_profile()` (radius `sqrt(q)`, cut at 95% of the leaf area), its size at the leaf area density `lad`, and the foliage clusters drawn inside it, whose heights follow the leaf area (`foliage_clusters()`); the shape is never computed here. The clusters are drawn under a seed of their own (`species_crowns()`), so they depend on the species alone and never move the trees.
- `R/figures.R`: the 2D figures, each a ggplot (or a patchwork) read from plant's tidy outputs, needing no realisation. A figure with model-specific panels attaches each by the columns the run carries (`water_panels()`), never by the model's name.
- `R/report.R`: `stand_report()`. Everything the report shows is computed here (`report_contents()`: the input tables, `stand_figures()` with a heading and account for each, the viewer page), so it is tested without Quarto; the template only lays it out.
- `inst/report/stand-report.qmd`: the report's Quarto template. It reads the saved contents; the saved figures keep plant and plantpress objects, so the Quarto process needs both on its library path, which `stand_report()` gives it.
- `R/landscape.R`: `realise_landscape()`, a mosaic of patches from one run, or a `plant_landscape_run` drawn patch by patch (`realise_linked()`). Mosaic patch ages and disturbances are drawn from the run's recorded `patch_density` (`patch_age_density()`), never from a disturbance regime written here. A linked landscape's patches are squares sized by their `area`, placed by `layout` (`landscape_layout()`), and its species are the union of its patches' identical strategies (`landscape_species()`); every landscape carries that species list and each stand's mapping into it. `patch_positions()` is the rule by which a patch arranges its stand's trees, which the viewer follows; `landscape_bundle()` is its renderer bundle.
- `R/viewer.R`: `write_viewer()` and the viewer's JSON contract (`stand_bundle()`, `bundle_json()`, `pack_u16()`).
- `inst/viewer/viewer.html`: the viewer template. It is a page fragment (no `<html>`/`<head>`); `write_viewer(standalone = TRUE)` wraps it. Tokens `__STAND_TITLE__`, `__STAND_DATA__` and `__CROWNS__` are filled in. It draws a stand as a landscape of one patch whose age is the time, so one drawing path serves both; a landscape's patches are drawn with level of detail by their distance from the camera, each at its own stand's side, its trees coloured by the landscape's species. A mosaic's panel shows its patch ages; a linked landscape's, a table of its patches, whose names are drawn on the ground.
- `R/film.R`: `render_film()`, which writes the bundle (`write_stand_json()`) and runs the Blender script headless; `find_blender()` looks for Blender.
- `inst/blender/stand_film.py`: the Blender script. It reads only the bundle, never plant, and draws as the viewer does (the same foliage clusters, placed and shaded by the same rules, palette, grow-in and fall); keep the two in step when either changes how a tree is drawn. Run it by hand with `blender -b --factory-startup --python inst/blender/stand_film.py -- --stand stand.json --out film.mp4` (`--help` for the options), or without `-b` to open the stand in Blender's window.
- `inst/examples/make_demo.R`: the two-species FF16 demo; `inst/examples/make_landscape.R` draws it as a mosaic of patches (`make landscape`); `inst/examples/make_linked.R` draws plant's TF24 ridge and gully as a linked landscape (`make linked`); `inst/examples/make_film.R` renders it as a film.
- `tests/testthat/test-models.R`: one realise-and-draw test per model (FF16, TF24, K93), for a stand, a mosaic and a linked landscape. `test-linked.R` tests linked landscapes.

## Build & test

- `make install` (runs roxygen first), `make test`, `make check`, `make demo`.
- plantpress is built against the plant ref pinned in `DESCRIPTION`'s `Remotes` (a release tag, `v3.0.0`), which `.plant-interface-version` also records with the breaking changes absorbed so far. Build that ref, because the site-library copy can lag.
- `vignettes/plantpress.Rmd` is the worked example, run on CI by `R CMD check`; keep its run small (it is a short, sparse FF16 stand), because the README's 100-year demo peaks at several GB.
- Runs must carry density in birth date: `plant::control(node_density_coordinate = "birth_date")`.
- The Blender tests (`test-film.R`) skip where Blender is not installed, as on CI; run them locally before changing the bundle or the script. On macOS, `brew install --cask blender`. Look at a render by writing a still (`render_film(stand, "x.png", still = 50)`) and reading the PNG.
- To look at the viewer, write a page and screenshot it with headless Chrome: `--headless=new --use-angle=swiftshader --enable-unsafe-swiftshader --screenshot`. Headless Chrome will not go narrower than about 500 px, so a narrower screenshot is cropped rather than reflowed.

## Gotchas

- `plant::expand_state()` pairs species with strategies by number since plant#800; before it, splitting on the character `species` paired them wrongly from the tenth species on. Keep the pin past #800.
- Test counts against plant's integral at collected steps, or the nearest one: a frame between steps compares with a total from a different time.
- Tree placement is quadratic in the trees it spaces, so only large crowns (or, with no crowns, the widest stems) are spaced from one another (see `place_trees()`).
- A tidied run's strategies carry an empty `shading_model`; the run's own is `tidy(res)$control`, which `species_crown()` passes to plant.
- The report embeds the viewer as an iframe's `srcdoc`, so its page-wide styles stay out of the report. Quarto rewrites any raw HTML table it finds, even one escaped inside that attribute, so the template sets `html-table-processing: none`; the render test checks that the viewer arrives whole.
- The bundle's JSON keeps four significant digits, so `pack_u16()` rounds each variable's `min` down and `scale` up to four digits before packing. A number packed with more digits than are written decodes off by many steps.
- Blender's API moves between versions; the script was written against Blender 5.3. A vector attribute is set through `vector`, a colour through `color`, and a quaternion or float through `value`.
- A figure's labels use plotmath (`yr^{-1}`), not the superscript minus character, which some devices' fonts lack.

## Plant family

`plantpress` is part of the **plant family** in the [`traitecoevo`](https://github.com/traitecoevo)
org — a hub-and-spoke set of packages built around the
[`plant`](https://github.com/traitecoevo/plant) size- and trait-structured forest model.

- **Docs hub** — family user guides & theory: <https://traitecoevo.github.io/overstorey/>
- **Cross-package orientation** — how the family fits together (who depends on whom,
  source-of-truth rules, cross-repo gotchas) lives in
  [`plant-meta`](https://github.com/traitecoevo/plant-meta); start with its
  [`AGENTS.md`](https://github.com/traitecoevo/plant-meta/blob/main/AGENTS.md). Keep
  family-wide concerns there, not here.
- **Issues & board** — follow the
  [issue guide](https://github.com/traitecoevo/plant-meta/blob/main/governance/issue-guide.md);
  work is tracked on [board #5](https://github.com/orgs/traitecoevo/projects/5) (new issues
  auto-add with no Status = the triage queue). Labels: `bug` / `task` / `epic` plus `blocked`,
  `needs-info`, `cross-package`, `breaking`, `question`.
- **Commit messages** — the repo squash-merges, so a PR's title and body are copied verbatim into
  permanent history. Keep them short and durable, and put the working detail (measurements,
  alternatives rejected, what you tried first) in the first PR comment instead — see
  [`commit-messages.md`](https://github.com/traitecoevo/plant-meta/blob/main/governance/commit-messages.md).
