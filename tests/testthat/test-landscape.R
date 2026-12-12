## A mosaic of patches whose ages come from the run's own patch-age density.

## The density's integral of g(age), by the trapezium on the run's steps.
integral <- function(ages, g) {
  y <- g(ages$age) * ages$density
  sum(diff(ages$age) * (y[-1] + y[-length(y)]) / 2)
}

test_that("starting ages follow the run's patch-age density", {
  skip_if_not_installed("plant")
  ages <- patch_age_density(ff16_run())
  expect_equal(ages$age[1], 0)
  expect_equal(ages$cdf[nrow(ages)], 1)
  a <- with_seed(1, starting_ages(ages, 20000))
  expect_true(all(a >= 0 & a <= max(ages$age)))
  expected <- integral(ages, identity) / integral(ages, function(x) 1)
  expect_equal(mean(a), expected, tolerance = 0.02)
  for (q in c(5, 10, 20)) {
    expect_lt(abs(mean(a <= q) - stats::approx(ages$age, ages$cdf, q)$y), 0.01)
  }
})

test_that("a patch's next disturbance follows its survival from its age", {
  skip_if_not_installed("plant")
  ages <- patch_age_density(ff16_run())
  ## The survival is the density over its value at age 0.
  survival <- function(t) stats::approx(ages$age, ages$density, t)$y / ages$density[1]
  a <- 10
  t_next <- with_seed(2, next_disturbance(ages, rep(a, 20000)))
  expect_true(all(t_next >= a & t_next <= max(ages$age)))
  for (t in c(15, 20, 30)) {
    expect_lt(abs(mean(t_next > t) - survival(t) / survival(a)), 0.01)
  }
})

test_that("the mosaic's ages stay stationary as patches are disturbed", {
  skip_if_not_installed("plant")
  ages <- patch_age_density(ff16_run())
  with_seed(3, {
    start <- starting_ages(ages, 5000)
    d <- draw_disturbances(ages, start, 40)
  })
  expect_true(all(d$time > 0 & d$time <= 40))
  expect_false(is.unsorted(order(d$patch, d$time)))
  land <- list(patches = data.frame(patch = seq_along(start), age = start),
               disturbances = d)
  expect_equal(patch_ages(land, 0), start)
  for (time in c(10, 40)) {
    now <- patch_ages(land, time)
    expect_true(all(now >= 0 & now <= max(ages$age) + 1e-9))
    for (q in c(5, 10, 20)) {
      expect_lt(abs(mean(now <= q) - stats::approx(ages$age, ages$cdf, q)$y), 0.02)
    }
  }
  ## A disturbed patch restarts at age 0 and ages from there.
  p <- d$patch[1]
  expect_equal(patch_ages(land, d$time[1] + 1)[p], 1)
})

test_that("a landscape refuses runs that record no patch-age density", {
  skip_if_not_installed("plant")
  p <- plant::default_parameters("FF16", quiet = TRUE)
  p$max_patch_lifetime <- 3
  p$fitness_weighting <- "none"
  p <- plant::add_strategies(p, plant::trait_matrix(0.0825, "lma"), birth_rate = 20)
  run <- plant::run(p, control = plant::control(node_density_coordinate = "birth_date"),
                    record = "steps")
  expect_error(realise_landscape(run), "weighting is \"none\"")

  resumed <- ff16_run()
  resumed$steps <- resumed$steps[resumed$steps$time > 1, ]
  expect_error(patch_age_density(resumed), "restarts its patches at age 0")

  ## Stopped at half the patches' lifetime, many patches outlive the run.
  short <- ff16_run()
  short$steps <- short$steps[short$steps$time <= 20, ]
  expect_warning(patch_age_density(short), "outlive this run")
  expect_silent(patch_age_density(ff16_run()))
})

test_that("a landscape realises, and keeps the caller's random state", {
  skip_if_not_installed("plant")
  set.seed(42)
  before <- stats::runif(1)
  set.seed(42)
  land <- realise_landscape(ff16_run(), patches = c(2, 3), side = 10,
                            min_size = 2, n_stands = 2)
  expect_equal(stats::runif(1), before)
  expect_s3_class(land, "plantpress_landscape")
  expect_output(print(land), "2 x 3 patches of 10 m")
  tab <- land$patches
  expect_equal(nrow(tab), 6)
  expect_equal(tab$row, rep(1:2, each = 3))
  expect_equal(tab$col, rep(1:3, 2))
  expect_equal(tab$stand, rep(1:2, 3))
  expect_true(all(tab$turn %in% 0:3))
  expect_length(land$stands, 2)
  ## Each stand has its own seed, so their trees differ.
  expect_false(isTRUE(all.equal(land$stands[[1]]$trees, land$stands[[2]]$trees)))
  expect_equal(land$stands[[1]]$meta$seed, 2)
  expect_equal(land$meta$years, max(ff16_run()$steps$time))
  ## The same seed gives the same landscape.
  again <- realise_landscape(ff16_run(), patches = c(2, 3), side = 10,
                             min_size = 2, n_stands = 2)
  expect_equal(again$patches, land$patches)
  expect_equal(again$disturbances, land$disturbances)
})

test_that("each patch draws its stand's trees shifted, mirrored and turned", {
  skip_if_not_installed("plant")
  land <- realise_landscape(ff16_run(), patches = 4, side = 10, min_size = 2,
                            seed = 5)
  stand <- land$stands[[1]]
  ## Distances on the torus, which the shift, mirror and turns all keep.
  torus <- function(x, y) {
    dx <- abs(outer(x, x, `-`))
    dy <- abs(outer(y, y, `-`))
    sqrt(pmin(dx, 10 - dx)^2 + pmin(dy, 10 - dy)^2)
  }
  j <- seq_len(min(200, nrow(stand$trees)))
  d0 <- torus(stand$trees$x[j], stand$trees$y[j])
  for (i in seq_len(nrow(land$patches))) {
    xy <- patch_positions(land, i)
    expect_true(all(abs(xy$x) <= 5 & abs(xy$y) <= 5))
    expect_equal(torus(xy$x[j], xy$y[j]), d0, tolerance = 1e-9)
  }
  ## The patches are arranged differently.
  first <- patch_positions(land, 1)
  expect_false(isTRUE(all.equal(first, patch_positions(land, 2))))
  ## No shift, mirror or turn leaves the stand centred on the patch.
  land$patches[1, c("shift_x", "shift_y", "turn", "mirror")] <- list(0, 0, 0L, FALSE)
  expect_equal(patch_positions(land, 1),
               data.frame(x = stand$trees$x - 5, y = stand$trees$y - 5))
  land$patches$turn[1] <- 1L
  expect_equal(patch_positions(land, 1),
               data.frame(x = 5 - stand$trees$y, y = stand$trees$x - 5))
})

test_that("a landscape's bundle holds its stands' bundles and its patches", {
  skip_if_not_installed("plant")
  land <- realise_landscape(ff16_run(), patches = c(2, 2), side = 10,
                            min_size = 2, n_stands = 2)
  file <- withr::local_tempfile(fileext = ".html")
  write_viewer(land, file)
  html <- paste(readLines(file), collapse = "\n")
  expect_match(html, "<title>Landscape through time</title>", fixed = TRUE)
  json <- regmatches(html, regexpr('(?s)id="stand-data">.*?</script>', html, perl = TRUE))
  data <- jsonlite::fromJSON(sub("</script>$", "", sub('^id="stand-data">', "", json)),
                             simplifyVector = FALSE)
  expect_identical(data$kind, "landscape")
  expect_length(data$stands, 2)
  one <- jsonlite::fromJSON(bundle_json(land$stands[[2]], colour_columns(land$stands[[2]])),
                            simplifyVector = FALSE)
  expect_equal(data$stands[[2]], one[names(data$stands[[2]])])
  expect_equal(unlist(data$patches$stand), land$patches$stand - 1)
  expect_equal(unlist(data$patches$age), land$patches$age, tolerance = 1e-3)
  expect_equal(unlist(data$disturbances$patch), land$disturbances$patch - 1)
  expect_equal(length(data$ages$age), nrow(land$ages))

  stand_file <- withr::local_tempfile(fileext = ".json")
  write_stand_json(land, stand_file)
  expect_identical(jsonlite::fromJSON(stand_file)$kind, "landscape")
  expect_error(render_film(land, "x.mp4"), "draws a plantpress_stand")
})
