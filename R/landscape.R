#' Realise a landscape of patches at different ages since disturbance
#'
#' A mosaic of independent patches from one run, each at its own age since it
#' was last disturbed: the stationary landscape that plant's patch-age
#' weighting stands for. Each patch starts at an age drawn from the patch-age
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
#' @inheritParams realise_stand
#' @param patches The mosaic's rows and columns of patches: one number for a
#'   square.
#' @param side Side of each square patch (m).
#' @param years How long the landscape is followed, in years. By default, the
#'   run's length.
#' @param n_stands How many stands to realise, each from its own seed
#'   (`seed + i` for the `i`th), shared out among the patches in turn. More
#'   stands make patches independent samples of the run, at the cost of a
#'   realisation each and as much again in the viewer's page.
#' @param seed Random seed for the patches' ages, disturbances and
#'   arrangements. The caller's random state is left untouched.
#' @return A `plantpress_landscape`: `meta`, `stands` (a list of
#'   `plantpress_stand`s), `patches` (one row per patch: its `stand`, `row` and
#'   `col` in the mosaic, the arrangement of its trees `shift_x`, `shift_y`,
#'   `turn` and `mirror`, and its `age` at the start), `disturbances` (one row
#'   per disturbance: the `patch`, the landscape's `time` and the `age` the
#'   patch had reached) and `ages` (the run's patch-age density, by `age`).
#'   Draw it with [write_viewer()].
#' @export
realise_landscape <- function(x, patches = 5, side = 20, years = NULL,
                              frames_per_year = 2, min_size = NULL, lad = 1,
                              n_stands = 1, seed = 1) {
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
    tab <- data.frame(patch = i + 1L, stand = i %% n_stands + 1L,
                      row = i %/% dims[2] + 1L, col = i %% dims[2] + 1L,
                      shift_x = stats::runif(n, 0, side),
                      shift_y = stats::runif(n, 0, side),
                      turn = sample(0:3, n, replace = TRUE),
                      mirror = stats::runif(n) < 0.5,
                      age = starting_ages(ages, n))
    disturbances <- draw_disturbances(ages, tab$age, years)
  })
  meta <- stands[[1]]$meta
  meta$seed <- seed
  meta[c("rows", "cols", "years", "n_stands")] <- list(dims[1], dims[2], years,
                                                       n_stands)
  structure(list(meta = meta, stands = stands, patches = tab,
                 disturbances = disturbances,
                 ages = ages[c("age", "density")]),
            class = "plantpress_landscape")
}

#' @export
print.plantpress_landscape <- function(x, ...) {
  m <- x$meta
  cat(sprintf("<plantpress_landscape> %s, %d x %d patches of %g m, %g years\n",
              m$model, m$rows, m$cols, m$side, m$years))
  cat(sprintf("  ages at the start %.1f to %.1f years (mean %.1f); %d disturbances\n",
              min(x$patches$age), max(x$patches$age), mean(x$patches$age),
              nrow(x$disturbances)))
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
## shifted on the torus, mirrored, then turned by quarter turns. The viewer
## draws by the same rule.
patch_positions <- function(landscape, i) {
  p <- landscape$patches[i, ]
  stand <- landscape$stands[[p$stand]]
  side <- landscape$meta$side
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

## The landscape's renderer bundle: each stand's bundle, the patches and the
## disturbances (patches 0-based), and the run's patch-age density.
landscape_bundle <- function(landscape, colour_by = character(0)) {
  tab <- landscape$patches
  d <- landscape$disturbances
  list(kind = "landscape",
       meta = landscape$meta,
       stands = lapply(landscape$stands, stand_bundle, colour_by = colour_by),
       patches = lapply(list(stand = tab$stand - 1L, row = tab$row - 1L,
                             col = tab$col - 1L, shift_x = tab$shift_x,
                             shift_y = tab$shift_y, turn = tab$turn,
                             mirror = tab$mirror, age = tab$age), I),
       disturbances = lapply(list(patch = d$patch - 1L, time = d$time,
                                  age = d$age), I),
       ages = lapply(landscape$ages, I))
}
