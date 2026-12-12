#' Realise a landscape of patches
#'
#' Two kinds of landscape are drawn. From one run, a *mosaic* of independent
#' patches, each at its own age since it was last disturbed: the stationary
#' landscape that plant's patch-age weighting stands for. From a
#' `plant_landscape_run` (`plant::run(plant::landscape(...))`), its *linked*
#' patches, each drawn from its own run, all at the landscape's one age.
#'
#' **A mosaic.** Each patch starts at an age drawn from the patch-age
#' density the run recorded, all patches then age together, and a patch is
#' reset to age 0 when it is disturbed, its next disturbance drawn from the
#' survival conditional on its age. Started from the stationary density, the
#' mix of ages holds steady while single patches are disturbed and regrow.
#'
#' The ages come from the run's own record. Under plant's default
#' `fitness_weighting = "patch_age"` a run records at every step
#' `patch_density`, the stationary density of patch ages \eqn{p(a)}, and for
#' any disturbance regime that density is the survival over the mean interval
#' between disturbances, so the survival is \eqn{S(a) = p(a)/p(0)}. Starting
#' ages invert the integral of \eqn{p} over the run's steps, and a patch of age
#' \eqn{a} is next disturbed at the age \eqn{T} where \eqn{p(T) = U p(a)}, with
#' \eqn{U} uniform. A patch cannot be drawn older than the run, so one that
#' survives to the run's end is disturbed there. A run under another weighting
#' records no patch-age density, and is refused.
#'
#' Every patch shows a realised stand ([realise_stand()]), at its own age. One
#' stand serves them all by default; each patch shows its trees shifted on the
#' torus they were placed on, turned by a whole number of quarter turns and
#' perhaps mirrored, so no two patches look alike. Like the trees' positions,
#' these are a seeded visual device: patches in plant are not in space.
#'
#' **A linked landscape.** Each patch of a `plant_landscape_run` is realised
#' as a stand of its own (the `i`th with seed `seed + i`), and every patch
#' shows the landscape's one age since its patches started together, so there
#' are no disturbances to draw. A patch is a square whose area is in proportion
#' to its share of the landscape's `area`, the largest `side` across, so the
#' trees drawn sample each patch's density over that much ground, and totals
#' over the ground drawn weight the patches by area, as plant's landscape
#' fitness does. The patches lie in the cells of `layout`, each cell `side`
#' wide; the flows between them are not drawn. A species is the same in two
#' patches when its strategy is identical there, and is coloured and labelled
#' alike wherever it grows. Since each patch carries a stand of its own, the
#' viewer's page grows by one stand's size per patch: about 10 MB for each
#' patch of a 100-year run at the default `min_size`. A stochastic landscape,
#' or one whose patches are of different models, is refused.
#'
#' @inheritParams realise_stand
#' @param x A run, as [realise_stand()] takes, for a mosaic; or a
#'   `plant_landscape_run` recorded with `record = "steps"`, whose patches
#'   each carry density in birth date, for a linked landscape.
#' @param patches The mosaic's rows and columns of patches: one number for a
#'   square. Not for a linked landscape, which is laid out by `layout`.
#' @param side Side of each square patch (m); for a linked landscape, of the
#'   largest patch and of each cell of the layout.
#' @param years How long the mosaic is followed, in years. By default, the
#'   run's length; a linked landscape is followed for its run's length.
#' @param n_stands How many stands to realise, each from its own seed
#'   (`seed + i` for the `i`th), shared out among the patches in turn. More
#'   stands make patches independent samples of the run, at the cost of a
#'   realisation each and as much again in the viewer's page.
#'   Not for a linked landscape, which realises one stand per patch.
#' @param seed Random seed for the patches' ages, disturbances and
#'   arrangements, and for the stands (the `i`th from `seed + i`). The
#'   caller's random state is left untouched.
#' @param layout For a linked landscape, where its patches lie: a character
#'   matrix of the patches' names, as [plant::lattice_flows()] takes, with `NA`
#'   for an empty cell, naming every patch once. By default, one row in the
#'   landscape's order.
#' @return A `plantpress_landscape`: `meta` (`linked` says which kind),
#'   `stands` (a list of `plantpress_stand`s), `species` (the landscape's
#'   species: `id`, `label` and, with crowns, `eta_c`), `crowns` (their crowns,
#'   or `NULL`), `stand_species` (for each stand, the landscape's `id` of each
#'   of its species), `patches` (one row per patch: its `name`, its `area` as
#'   a share of the landscape's, its `stand`, `row` and `col`, the arrangement
#'   of its trees `shift_x`, `shift_y`, `turn` and `mirror`, and its `age` at
#'   the start), `disturbances` (one row per disturbance: the `patch`, the
#'   landscape's `time` and the `age` the patch had reached) and `ages` (for a
#'   mosaic, the run's patch-age density by `age`; `NULL` for a linked
#'   landscape). Draw it with [write_viewer()].
#' @export
realise_landscape <- function(x, patches = 5, side = 20, years = NULL,
                              frames_per_year = 2, min_size = NULL, lad = 1,
                              n_stands = 1, seed = 1, layout = NULL) {
  if (inherits(x, "plant_landscape_run")) {
    given <- c(patches = !missing(patches), years = !is.null(years),
               n_stands = !missing(n_stands))
    if (any(given)) {
      stop("A linked landscape draws each of its patches once, at the ",
           "landscape's one age, laid out by `layout`; it takes no `",
           names(which(given))[1], "`", call. = FALSE)
    }
    return(realise_linked(x, layout, side, frames_per_year, min_size, lad, seed))
  }
  if (!is.null(layout)) {
    stop("`layout` lays out the patches of a plant_landscape_run; a mosaic of ",
         "one run is laid out by `patches`", call. = FALSE)
  }
  results <- tidied_run(x)
  ages <- patch_age_density(results)
  if (!is.numeric(patches) || !length(patches) %in% 1:2 || anyNA(patches) ||
      any(patches < 1 | patches %% 1 != 0)) {
    stop("`patches` is one or two whole numbers of at least 1", call. = FALSE)
  }
  dims <- rep_len(as.integer(patches), 2)
  if (is.null(years)) years <- max(ages$age)
  if (!is.numeric(years) || length(years) != 1 || !is.finite(years) || years < 0) {
    stop("`years` is one number of at least 0", call. = FALSE)
  }
  if (!is.numeric(n_stands) || length(n_stands) != 1 || !(n_stands >= 1) ||
      n_stands %% 1 != 0) {
    stop("`n_stands` is one whole number of at least 1", call. = FALSE)
  }
  n <- prod(dims)
  stands <- lapply(seq_len(n_stands), function(i) {
    realise_stand(results, side = side, frames_per_year = frames_per_year,
                  min_size = min_size, lad = lad, seed = seed + i)
  })
  with_seed(seed, {
    i <- seq_len(n) - 1L
    tab <- data.frame(patch = i + 1L, name = as.character(i + 1L),
                      area = 1 / n, stand = i %% n_stands + 1L,
                      row = i %/% dims[2] + 1L, col = i %% dims[2] + 1L,
                      shift_x = stats::runif(n, 0, side),
                      shift_y = stats::runif(n, 0, side),
                      turn = sample(0:3, n, replace = TRUE),
                      mirror = stats::runif(n) < 0.5,
                      age = starting_ages(ages, n))
    disturbances <- draw_disturbances(ages, tab$age, years)
  })
  new_landscape(stands, stands[[1]]$species, stands[[1]]$crowns,
                lapply(stands, function(s) s$species$id), tab, disturbances,
                ages[c("age", "density")],
                list(seed = seed, side = side, rows = dims[1], cols = dims[2],
                     years = years, n_stands = n_stands, linked = FALSE))
}

## A landscape from its parts; `meta` adds to and overrides the first stand's.
new_landscape <- function(stands, species, crowns, stand_species, patches,
                          disturbances, ages, meta) {
  m <- stands[[1]]$meta
  m[names(meta)] <- meta
  structure(list(meta = m, stands = stands, species = species, crowns = crowns,
                 stand_species = stand_species, patches = patches,
                 disturbances = disturbances, ages = ages),
            class = "plantpress_landscape")
}

## A plant_landscape_run, one stand per patch: each patch a square in
## proportion to its area, all at the landscape's one age, laid out by `layout`.
realise_linked <- function(x, layout, side, frames_per_year, min_size, lad,
                           seed) {
  if (identical(x$method, "stochastic")) {
    stop("A stochastic landscape's patches are individuals already, not ",
         "densities to sample trees from: run the landscape deterministically",
         call. = FALSE)
  }
  runs <- lapply(plant::tidy(x), tidied_run)
  names <- names(runs)
  models <- vapply(runs, function(r) run_size(r)$model, "")
  if (length(unique(models)) > 1) {
    stop("A landscape's patches are drawn alike only when they are of one ",
         "model; these are ", paste(unique(models), collapse = ", "),
         call. = FALSE)
  }
  layout <- landscape_layout(layout, names)
  area <- patch_areas(x$landscape$area, names)
  sides <- side * sqrt(area / max(area))
  stands <- lapply(seq_along(runs), function(i) {
    realise_stand(runs[[i]], side = sides[[i]], frames_per_year = frames_per_year,
                  min_size = min_size, lad = lad, seed = seed + i)
  })
  sp <- landscape_species(runs, stands, models[[1]])
  cell <- match(names, layout) - 1L
  n <- length(names)
  tab <- data.frame(patch = seq_len(n), name = names,
                    area = area / sum(area), stand = seq_len(n),
                    row = cell %% nrow(layout) + 1L,
                    col = cell %/% nrow(layout) + 1L,
                    shift_x = 0, shift_y = 0, turn = 0L, mirror = FALSE, age = 0)
  none <- data.frame(patch = integer(0), time = numeric(0), age = numeric(0))
  new_landscape(stands, sp$species, sp$crowns, sp$stand_species, tab, none,
                NULL, list(seed = seed, side = side, rows = nrow(layout),
                           cols = ncol(layout),
                           years = max(stands[[1]]$times),
                           n_stands = n, linked = TRUE))
}

## The patches' areas in their order. plant's landscape() names them, but a
## landscape edited before its run may hold none (equal patches) or unnamed
## ones (in the patches' order), as plant's run() reads them.
patch_areas <- function(area, names) {
  if (is.null(area)) area <- rep(1, length(names))
  if (is.null(names(area))) names(area) <- names
  unname(area[names])
}

## Where a linked landscape's patches lie: a matrix of their names with NA for
## an empty cell, every patch once; by default one row in their order.
landscape_layout <- function(layout, names) {
  if (is.null(layout)) return(matrix(names, nrow = 1))
  if (!is.matrix(layout) || !(is.character(layout) || all(is.na(layout))) ||
      any(layout[!is.na(layout)] == "")) {
    stop("`layout` is a character matrix of the patches' names, laid out as ",
         "they lie, with NA for an empty cell", call. = FALSE)
  }
  given <- layout[!is.na(layout)]
  problems <- c(
    unknown = paste(setdiff(given, names), collapse = ", "),
    repeated = paste(unique(given[duplicated(given)]), collapse = ", "),
    missing = paste(setdiff(names, given), collapse = ", "))
  problems <- problems[problems != ""]
  if (length(problems) > 0) {
    stop("`layout` names every patch of the landscape once (",
         paste(names, collapse = ", "), "); ",
         paste(names(problems), problems, sep = ": ", collapse = "; "),
         call. = FALSE)
  }
  layout
}

## The landscape's species: the union of its patches' strategies, the same
## species wherever a strategy is identical and drawn with the same crown,
## labelled by what varies across them all, each with the crown and eta_c of
## the first stand holding it. A crown also follows the run's control (its
## shading model), so identical parameters under two shading models are two
## species; the crown's outline and eta_c are compared, not anything a stand
## draws at random.
landscape_species <- function(runs, stands, model) {
  pars <- unlist(lapply(runs, function(r) lapply(r$p$strategies, `[[`, "pars")),
                 recursive = FALSE, use.names = FALSE)
  owner <- rep(seq_along(runs), vapply(runs, function(r) length(r$p$strategies), 0L))
  local <- sequence(vapply(runs, function(r) length(r$p$strategies), 0L))
  drawn <- lapply(seq_along(pars), function(i) {
    crown <- stands[[owner[i]]]$crowns[[local[i]]]
    list(pars[[i]], crown$profile, crown$eta_c)
  })
  seen <- list()
  key <- integer(length(pars))
  for (i in seq_along(pars)) {
    k <- Position(function(u) identical(u, drawn[[i]]), seen)
    if (is.na(k)) {
      seen[[length(seen) + 1L]] <- drawn[[i]]
      k <- length(seen)
    }
    key[i] <- k
  }
  first <- match(seq_along(seen), key)
  species <- data.frame(id = seq_along(seen),
                        label = strategy_labels(pars[first], model))
  crowns <- NULL
  if (!is.null(stands[[1]]$crowns)) {
    crowns <- lapply(first, function(i) stands[[owner[i]]]$crowns[[local[i]]])
    species$eta_c <- vapply(first, function(i) {
      stands[[owner[i]]]$species$eta_c[local[i]]
    }, 0)
  }
  list(species = species, crowns = crowns,
       stand_species = unname(split(key, factor(owner, seq_along(runs)))))
}

#' @export
print.plantpress_landscape <- function(x, ...) {
  m <- x$meta
  if (isTRUE(m$linked)) {
    cat(sprintf("<plantpress_landscape> %s, %d linked patches in a %d x %d layout, %g years\n",
                m$model, nrow(x$patches), m$rows, m$cols, m$years))
    cat(sprintf("  %s; %d species\n",
                paste(sprintf("%s (%.0f%% of the area)", x$patches$name,
                              100 * x$patches$area), collapse = ", "),
                nrow(x$species)))
  } else {
    cat(sprintf("<plantpress_landscape> %s, %d x %d patches of %g m, %g years\n",
                m$model, m$rows, m$cols, m$side, m$years))
    cat(sprintf("  ages at the start %.1f to %.1f years (mean %.1f); %d disturbances\n",
                min(x$patches$age), max(x$patches$age), mean(x$patches$age),
                nrow(x$disturbances)))
  }
  cat(sprintf("  %d stand(s), up to %d trees at once in one\n", m$n_stands,
              max(vapply(x$stands, function(s) {
                max(c(0L, tabulate(s$rows$frame)))
              }, 0L))))
  invisible(x)
}

## The run's patch-age density at its steps, and its integral normalised to one
## at the run's end. Only the patch-age weighting records a density of patch
## ages: "none" records 1 throughout and "window" an arrival weighting.
patch_age_density <- function(results) {
  weighting <- results$p$fitness_weighting
  if (!identical(weighting, "patch_age")) {
    stop("A landscape draws its patches' ages from the patch-age density a ",
         "run records under fitness_weighting = \"patch_age\"; this run's ",
         "weighting is \"", weighting, "\", which records none", call. = FALSE)
  }
  s <- results$steps[!duplicated(results$steps$time), ]
  s <- s[order(s$time), ]
  if (s$time[1] > 0) {
    stop("A landscape restarts its patches at age 0, and this run starts at ",
         signif(s$time[1], 3), " years", call. = FALSE)
  }
  d <- s$patch_density
  ## A patch that outlives the run is disturbed at its end. For a run to
  ## max_patch_lifetime that is one patch in 16,000; one stopped early cuts
  ## more short.
  outlive <- d[length(d)] / d[1]
  if (outlive > 0.01) {
    warning(sprintf(paste0("%.0f%% of patches outlive this run's %g years, ",
                           "and are disturbed at its end"),
                    100 * outlive, signif(max(s$time), 3)), call. = FALSE)
  }
  cum <- c(0, cumsum(diff(s$time) * (d[-1] + d[-length(d)]) / 2))
  data.frame(age = s$time, density = d, cdf = cum / cum[length(cum)])
}

## Ages drawn from the density, by inverting its integral.
starting_ages <- function(ages, n) {
  first_reaching(ages$cdf, ages$age, stats::runif(n))
}

## The age at which each patch of age `a` is next disturbed: the survival is
## the density over its value at age 0, so the patch survives to T with
## probability p(T) / p(a). Past the run's end it is disturbed at the end.
next_disturbance <- function(ages, a) {
  p_a <- stats::approx(ages$age, ages$density, xout = a, rule = 2)$y
  target <- stats::runif(length(a)) * p_a
  ## The first age at which the falling density reaches the target.
  t_next <- first_reaching(-ages$density, ages$age, -target)
  pmax(t_next, a)
}

## The generalised inverse of a non-decreasing y over x: the first x at which
## y reaches each target, linear within the step that brackets it, and the
## ends beyond them. A flat stretch of y is passed over to its start.
first_reaching <- function(y, x, target) {
  n <- length(y)
  j <- findInterval(target, y, left.open = TRUE)
  out <- ifelse(j == 0L, x[1], x[n])
  mid <- j > 0L & j < n
  k <- j[mid]
  out[mid] <- x[k] + (target[mid] - y[k]) / (y[k + 1L] - y[k]) * (x[k + 1L] - x[k])
  out
}

## Every disturbance in the landscape's first `years`: from its starting age a
## patch runs to its next disturbance, restarts at age 0, and so on.
draw_disturbances <- function(ages, age, years) {
  out <- list()
  time <- numeric(length(age))
  live <- seq_along(age)
  while (length(live) > 0) {
    at <- next_disturbance(ages, age[live])
    time[live] <- time[live] + at - age[live]
    hit <- time[live] <= years
    out[[length(out) + 1]] <- data.frame(patch = live[hit], time = time[live][hit],
                                         age = at[hit])
    live <- live[hit]
    age[live] <- 0
  }
  d <- do.call(rbind, out)
  d <- d[order(d$patch, d$time), ]
  rownames(d) <- NULL
  d
}

## Each patch's age at the landscape's time `time`: its starting age plus the
## time, or the time since its last disturbance.
patch_ages <- function(landscape, time) {
  tab <- landscape$patches
  d <- landscape$disturbances
  d <- d[d$time <= time, ]
  last <- as.vector(tapply(d$time, factor(d$patch, levels = tab$patch), max))
  ifelse(is.na(last), tab$age + time, time - last)
}

## Where patch `i` draws its stand's trees, relative to the patch's centre:
## shifted on the torus of its stand's side, mirrored, then turned by quarter
## turns. The viewer draws by the same rule.
patch_positions <- function(landscape, i) {
  p <- landscape$patches[i, ]
  stand <- landscape$stands[[p$stand]]
  side <- stand$meta$side
  u <- (stand$trees$x + p$shift_x) %% side - side / 2
  v <- (stand$trees$y + p$shift_y) %% side - side / 2
  if (p$mirror) u <- -u
  for (k in seq_len(p$turn)) {
    w <- u
    u <- -v
    v <- w
  }
  data.frame(x = u, y = v)
}

## The landscape's renderer bundle: each stand's bundle, the landscape's
## species and, per stand, the landscape's index of each of its species, the
## patches and the disturbances (indices 0-based), and for a mosaic the run's
## patch-age density.
landscape_bundle <- function(landscape, colour_by = character(0)) {
  tab <- landscape$patches
  d <- landscape$disturbances
  out <- list(kind = "landscape",
       meta = landscape$meta,
       stands = lapply(landscape$stands, stand_bundle, colour_by = colour_by),
       species = species_bundle(landscape$species, landscape$crowns),
       stand_species = lapply(landscape$stand_species, function(k) I(k - 1L)),
       patches = lapply(list(name = tab$name, area = tab$area,
                             stand = tab$stand - 1L, row = tab$row - 1L,
                             col = tab$col - 1L, shift_x = tab$shift_x,
                             shift_y = tab$shift_y, turn = tab$turn,
                             mirror = tab$mirror, age = tab$age), I),
       disturbances = lapply(list(patch = d$patch - 1L, time = d$time,
                                  age = d$age), I))
  if (!is.null(landscape$ages)) out$ages <- lapply(landscape$ages, I)
  out
}
