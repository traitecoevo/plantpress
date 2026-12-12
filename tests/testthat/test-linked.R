## A plant_landscape_run drawn patch by patch, at the landscape's one age.

test_that("a linked landscape realises each patch at the landscape's one age", {
  skip_if_not_installed("plant")
  layout <- matrix(c("ridge", NA, "gully", "flat"), 2)
  land <- realise_landscape(linked_run(), side = 10, min_size = 1, layout = layout)
  expect_s3_class(land, "plantpress_landscape")
  expect_true(land$meta$linked)
  expect_output(print(land), "3 linked patches in a 2 x 2 layout")
  tab <- land$patches
  expect_identical(tab$name, c("ridge", "gully", "flat"))
  expect_equal(tab$area, c(0.6, 0.2, 0.2))
  expect_equal(tab$stand, 1:3)
  ## Where the layout puts them, its empty cell left out.
  expect_equal(tab$row, c(1, 1, 2))
  expect_equal(tab$col, c(1, 2, 2))
  expect_equal(c(land$meta$rows, land$meta$cols), c(2, 2))
  ## Each patch is a square in proportion to its area, the largest `side`,
  ## and draws its trees within it.
  sides <- vapply(land$stands, function(s) s$meta$side, 0)
  expect_equal(sides, 10 * sqrt(c(1, 1 / 3, 1 / 3)))
  expect_equal(land$meta$side, 10)
  for (i in 1:3) {
    xy <- patch_positions(land, i)
    expect_true(all(abs(xy$x) <= sides[i] / 2 & abs(xy$y) <= sides[i] / 2))
  }
  ## Every patch is at the landscape's age, and none is disturbed.
  expect_equal(nrow(land$disturbances), 0)
  expect_null(land$ages)
  expect_equal(patch_ages(land, 7), rep(7, 3))
  expect_equal(land$meta$years, 10)
  ## Stand i is realised with seed + i.
  expect_equal(vapply(land$stands, function(s) s$meta$seed, 0), 2:4)
  ## By default the patches lie in one row, in the landscape's order.
  row <- realise_landscape(linked_run(), side = 10, min_size = 1)
  expect_equal(row$patches$row, rep(1, 3))
  expect_equal(row$patches$col, 1:3)
})

test_that("a smaller patch samples its density over its own ground", {
  skip_if_not_installed("plant")
  runs <- plant::tidy(linked_run())
  land <- realise_landscape(linked_run(), side = 30, min_size = 1)
  for (i in 1:3) {
    st <- land$stands[[i]]
    totals <- plant::integrate_over_size_distribution(runs[[i]]$species, lower = 1)
    for (t in c(5, 10)) {
      f <- which.min(abs(st$times - t))
      ## Frames fall between collected steps; take plant's total at the nearest.
      expected <- sum(vapply(split(totals, totals$species), function(ts) {
        ts$density[which.min(abs(ts$time - st$times[f]))]
      }, 0)) * st$meta$side^2
      got <- sum(st$rows$frame == f)
      expect_lte(abs(got - expected), max(0.1 * expected, 4 * sqrt(expected) + 2))
    }
  }
})

test_that("a species is the same wherever its strategy is identical", {
  skip_if_not_installed("plant")
  land <- realise_landscape(linked_run(), side = 10, min_size = 1)
  expect_identical(land$species$label, c("lma = 0.0825", "lma = 0.2", "lma = 0.1"))
  expect_equal(land$stand_species, list(1:2, 2L, 3L))
  expect_length(land$crowns, 3)
  ## Its crown is the first stand's holding it (the ridge's: each stand draws
  ## its own foliage clusters), with the outline every patch shares.
  expect_identical(land$crowns[[2]], land$stands[[1]]$crowns[[2]])
  expect_identical(land$crowns[[2]]$profile, land$stands[[2]]$crowns[[1]]$profile)
  ## The gully's one species is its run's species 1, and the ridge's species 2.
  expect_identical(land$stands[[2]]$species$label, "species 1")

  data <- page_data(land)
  expect_true(data$meta$linked)
  expect_equal(lapply(data$stand_species, unlist), list(0:1, 1L, 2L))
  ## A stand of one species keeps its mapping an array, which the viewer
  ## indexes.
  expect_true(all(vapply(data$stand_species, is.list, TRUE)))
  expect_identical(vapply(data$species, `[[`, "", "label"), land$species$label)
  expect_equal(unlist(data$species[[3]]$profile$r), land$crowns[[3]]$profile$r,
               tolerance = 1e-3)
  expect_identical(unlist(data$patches$name), c("ridge", "gully", "flat"))
  expect_equal(unlist(data$patches$area), c(0.6, 0.2, 0.2))
  expect_length(data$disturbances$patch, 0)
  expect_null(data$ages)
})

test_that("species match on their strategy, not birth rate or label", {
  skip_if_not_installed("plant")
  ## The same strategy seeded at two rates is one species; a different crown
  ## shape (eta, a parameter, not a trait) with the same lma is another.
  scenario <- function(eta, birth_rate) {
    p <- plant::default_parameters("FF16", quiet = TRUE)
    p$max_patch_lifetime <- 3
    p <- plant::add_strategies(p, plant::trait_matrix(eta, "eta"),
                               birth_rate = birth_rate)
    plant::scenario(p, control = plant::control(node_density_coordinate = "birth_date"))
  }
  res <- plant::run(plant::landscape(list(a = scenario(12, 20), b = scenario(12, 5),
                                          c = scenario(6, 20))),
                    record = "steps")
  land <- realise_landscape(res, side = 10, min_size = 0.5)
  expect_equal(land$stand_species, list(1L, 1L, 2L))
  expect_identical(land$species$label, c("eta = 12", "eta = 6"))
  expect_false(identical(land$crowns[[1]]$profile, land$crowns[[2]]$profile))

  ## Identical parameters drawn with another crown (as under another shading
  ## model) are another species.
  runs <- plant::tidy(res)
  stands <- land$stands
  expect_equal(landscape_species(runs, stands, "FF16")$stand_species, list(1L, 1L, 2L))
  stands[[2]]$crowns[[1]]$profile$r <- stands[[2]]$crowns[[1]]$profile$r * 0.9
  expect_equal(landscape_species(runs, stands, "FF16")$stand_species, list(1L, 2L, 3L))
})

test_that("a layout may order the patches as it likes", {
  skip_if_not_installed("plant")
  land <- realise_landscape(linked_run(), side = 10, min_size = 1,
                            layout = matrix(c("flat", "ridge", "gully"), 1))
  expect_identical(land$patches$name, c("ridge", "gully", "flat"))
  expect_equal(land$patches$col, c(2, 3, 1))
  expect_equal(land$patches$stand, 1:3)
})

test_that("patch areas are read as plant's run reads them", {
  expect_equal(patch_areas(c(gully = 1, ridge = 3), c("ridge", "gully")), c(3, 1))
  expect_equal(patch_areas(c(3, 1), c("ridge", "gully")), c(3, 1))
  expect_equal(patch_areas(NULL, c("ridge", "gully")), c(1, 1))
})

test_that("a linked landscape checks what it is given", {
  skip_if_not_installed("plant")
  res <- linked_run()
  expect_error(realise_landscape(res, patches = 2), "takes no `patches`")
  expect_error(realise_landscape(res, years = 5), "takes no `years`")
  expect_error(realise_landscape(res, n_stands = 2), "takes no `n_stands`")
  expect_error(realise_landscape(ff16_run(), layout = matrix("a")),
               "a mosaic of one run")
  expect_error(realise_landscape(res, layout = c("ridge", "gully", "flat")),
               "character matrix")
  expect_error(realise_landscape(res, layout = matrix(1:3, 1)), "character matrix")
  expect_error(realise_landscape(res, layout = matrix(c("ridge", "gully", ""), 1)),
               "character matrix")
  expect_error(realise_landscape(res, layout = matrix(NA, 2, 2)), "missing: ridge")
  expect_error(realise_landscape(res, layout = matrix(c("ridge", "gully", "hill", "flat"), 2)),
               "unknown: hill")
  expect_error(realise_landscape(res, layout = matrix(c("ridge", "gully", "ridge", "flat"), 2)),
               "repeated: ridge")
  expect_error(realise_landscape(res, layout = matrix(c("ridge", "gully"), 1)),
               "missing: flat")
  stochastic <- res
  stochastic$method <- "stochastic"
  expect_error(realise_landscape(stochastic), "stochastic landscape")

  ## Patches of two models would not be drawn alike.
  ff16 <- linked_landscape_run("FF16", list(a = 0.0825), 3)
  k93 <- linked_landscape_run("K93", list(b = 0.059), 3, trait = "b_0")
  mixed <- plant::run(plant::landscape(c(ff16$landscape$patches, k93$landscape$patches)),
                      record = "steps")
  expect_error(realise_landscape(mixed), "of one model; these are FF16, K93")
})
