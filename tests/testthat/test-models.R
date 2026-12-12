## Every model realises and draws from the one core: FF16 and TF24 with their
## crowns, K93, whose size is stem diameter, with its stems alone.

test_that("an FF16 run realises with crowns and draws", {
  skip_if_not_installed("plant")
  stand <- realise_stand(ff16_run(), side = 10)
  expect_true(stand$meta$has_crown)
  expect_identical(stand$meta$size_units, "m")
  expect_identical(stand$meta$min_size, 1.5)
  expect_gt(nrow(stand$trees), 0)
  data <- page_data(stand)
  expect_named(data$rows, c("size", "crown_scale", "stem_diameter"))
  expect_true(all(c("profile", "clusters", "eta_c") %in% names(data$species[[1]])))
  expect_length(data$species[[1]]$clusters$u, 24)
  expect_identical(vapply(data$colour, `[[`, "", "column"),
                   c("net_mass_production_dt", "area_leaf"))
})

test_that("a TF24 plant_run realises with crowns from its own shape and draws", {
  skip_if_not_installed("plant")
  run <- tf24_run()
  stand <- realise_stand(run, side = 10, min_size = 1)
  expect_identical(stand$meta$model, "TF24")
  expect_true(stand$meta$has_crown)
  expect_gt(nrow(stand$trees), 0)
  expect_true(all(c("opt_psi_leaf", "Tleaf", "area_leaf") %in% names(stand$rows)))
  long <- stand_long(stand)
  expect_true(all(is.finite(long$light_crown)))
  data <- page_data(stand)
  expect_named(data$rows, c("size", "crown_scale", "stem_diameter"))
})

test_that("a run's crowns take the shading model from its own control", {
  skip_if_not_installed("plant")
  ## The default control would give deep crowns, so a run that set another
  ## shading model shows whether its control reached the crowns.
  run <- birth_date_run("FF16", plant::trait_matrix(0.0825, "lma"), 10,
                        shading_model = "flat-top-soft-box")
  stand <- realise_stand(run, side = 10, min_size = 1)
  s <- plant::tidy(run)$p$strategies[[1]]
  soft <- species_crowns(list(s), plant::control(shading_model = "flat-top-soft-box"))
  expect_equal(stand$crowns, soft)
  expect_false(isTRUE(all.equal(stand$crowns, species_crowns(list(s)))))
})

test_that("a K93 plant_run realises as stems in its own units and draws", {
  skip_if_not_installed("plant")
  run <- k93_run()
  stand <- realise_stand(run, side = 20, min_size = 3)
  expect_identical(stand$meta$model, "K93")
  expect_false(stand$meta$has_crown)
  expect_identical(stand$meta$size, "stem diameter")
  expect_identical(stand$meta$size_units, "cm")
  expect_null(stand$crowns)
  expect_gt(nrow(stand$trees), 0)
  expect_false("crown_scale" %in% names(stand$rows))
  ## The size state is diameter in cm, the drawn stem in m.
  expect_equal(stand$rows$stem_diameter, stand$rows$height / 100)
  expect_true(all(stand$rows$height >= 3))
  long <- stand_long(stand)
  expect_true(all(is.na(long$crown_radius)))
  expect_true(all(long$light_crown > 0 & long$light_crown <= 1))
  ## The page carries no crowns and offers no colour K93 lacks.
  data <- page_data(stand)
  expect_named(data$rows, c("size", "stem_diameter"))
  expect_false("profile" %in% names(data$species[[1]]))
  expect_length(data$colour, 0)
  expect_identical(data$meta$size_units, "cm")
  ## The default threshold is 10 cm of stem diameter.
  expect_identical(realise_stand(run, side = 5)$meta$min_size, 10)
})

test_that("K93 stems spread across the patch", {
  skip_if_not_installed("plant")
  ## On a 4 x 4 grid of quadrats an even spread puts 1/16 of the stems in each.
  for (m in c(3, 10)) {
    long <- stand_long(realise_stand(k93_run(), side = 20, min_size = m))
    last <- long[long$frame == max(long$frame), ]
    q <- table(cut(last$x, seq(0, 20, 5)), cut(last$y, seq(0, 20, 5)))
    expect_lt(max(q) / sum(q), 2 / 16)
  }
})

test_that("stems spread however wide the widest grow", {
  ## An old K93 stand can hold stems as wide as crowns. Under the crowns'
  ## spacing the few widest would anchor and the next widest bunch away from
  ## them (a quarter to a half of them in one quadrat).
  set.seed(1)
  r <- c(rep(0.6, 3), rep(0.3, 300), stats::runif(1697, 0.01, 0.1))
  trees <- data.frame(r_max = r, birth_frame = 1L, death_frame = 100L)
  xy <- place_trees(trees, side = 20, stems = TRUE)
  wide <- r >= 0.25
  q <- table(cut(xy$x[wide], seq(0, 20, 5)), cut(xy$y[wide], seq(0, 20, 5)))
  expect_lt(max(q) / sum(q), 2 / 16)
})

test_that("a K93 stand with no stems above the threshold still draws", {
  skip_if_not_installed("plant")
  stand <- realise_stand(k93_run(), side = 5, min_size = 1e4)
  expect_equal(nrow(stand$trees), 0)
  long <- stand_long(stand)
  expect_equal(nrow(long), 0)
  data <- page_data(stand)
  expect_named(data$rows, c("size", "stem_diameter"))
  expect_length(unlist(data$trees), 0)
})

test_that("K93 counts follow plant's integral above the threshold", {
  skip_if_not_installed("plant")
  res <- plant::tidy(k93_run())
  stand <- realise_stand(res, side = 30, min_size = 3, seed = 3)
  totals <- plant::integrate_over_size_distribution(res$species, lower = 3)
  f <- length(stand$times)
  for (s in 1:2) {
    ts <- totals[totals$species == s, ]
    expected <- ts$density[which.min(abs(ts$time - stand$times[f]))] * 900
    got <- sum(stand$rows$frame == f & stand$trees$species[stand$rows$tree] == s)
    expect_lte(abs(got - expected), max(0.1 * expected, 4 * sqrt(expected) + 2))
  }
})

test_that("each model's run realises and draws as a landscape", {
  skip_if_not_installed("plant")
  ## FF16 and TF24 with crowns, K93 by its stems, through the one core.
  runs <- list(FF16 = list(ff16_run(), 2), TF24 = list(tf24_run(), 1),
               K93 = list(k93_run(), 3))
  for (model in names(runs)) {
    land <- realise_landscape(runs[[model]][[1]], patches = 2, side = 10,
                              min_size = runs[[model]][[2]])
    expect_identical(land$meta$model, model)
    expect_equal(nrow(land$patches), 4)
    expect_gt(nrow(land$stands[[1]]$trees), 0)
    data <- page_data(land)
    expect_identical(data$kind, "landscape")
    expect_identical(data$meta$has_crown, model != "K93")
    expect_named(data$stands[[1]]$rows,
                 c("size", if (model != "K93") "crown_scale", "stem_diameter"))
  }
})

test_that("each model's linked landscape realises and draws patch by patch", {
  skip_if_not_installed("plant")
  runs <- list(
    FF16 = list(linked_run(), 1),
    TF24 = list(linked_landscape_run("TF24", list(a = 0.07, b = 0.1), 3), 1),
    K93 = list(linked_landscape_run("K93", list(a = c(0.059, 0.08), b = 0.08), 40,
                                    area = c(2, 1), trait = "b_0"), 3))
  for (model in names(runs)) {
    land <- realise_landscape(runs[[model]][[1]], side = 10,
                              min_size = runs[[model]][[2]])
    expect_identical(land$meta$model, model)
    expect_true(land$meta$linked)
    expect_length(land$stands, nrow(land$patches))
    expect_true(all(vapply(land$stands, function(s) nrow(s$trees) > 0, TRUE)))
    data <- page_data(land)
    expect_identical(data$meta$has_crown, model != "K93")
    expect_length(data$species, nrow(land$species))
    ## Only a crowned model's species carry crowns.
    expect_identical(is.null(land$crowns), model == "K93")
    expect_identical(is.null(data$species[[1]]$profile), model == "K93")
    expect_named(data$stands[[1]]$rows,
                 c("size", if (model != "K93") "crown_scale", "stem_diameter"))
  }
})
