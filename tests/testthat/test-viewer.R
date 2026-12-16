test_that("write_viewer embeds the stand in one page", {
  skip_if_not_installed("plant")
  stand <- realise_stand(ff16_run(), side = 10, min_size = 2)
  page <- written_viewer_page(stand, simplify = TRUE, title = "Test stand")
  html <- page$html
  data <- page$data
  expect_false(grepl("__STAND_", html, fixed = TRUE))
  expect_match(html, "<title>Test stand</title>", fixed = TRUE)
  expect_match(html, "<!doctype html>", fixed = TRUE)
  expect_equal(length(data$times), length(stand$times))
  expect_equal(sum(data$trees$frames), nrow(stand$rows))
  expect_equal(data$colour$column, c("net_mass_production_dt", "area_leaf"))

  ## Every packed variable, read back from the page's own numbers, is the
  ## stand's to within half a step of the 16-bit packing.
  columns <- c(size = "height", crown_scale = "crown_scale",
               stem_diameter = "stem_diameter")
  for (v in names(columns)) {
    p <- data$rows[[v]]
    q <- readBin(jsonlite::base64_dec(p$data), "integer", n = nrow(stand$rows),
                 size = 2, signed = FALSE, endian = "little")
    expect_lte(max(abs(p$min + q * p$scale - stand$rows[[columns[v]]])),
               p$scale * 0.5 * (1 + 1e-6))
  }

  file <- withr::local_tempfile(fileext = ".html")
  expect_error(write_viewer(stand, file, colour_by = "no_such_column"), "Not in the stand")
  write_viewer(stand, file, standalone = FALSE)
  expect_false(grepl("<!doctype", paste(readLines(file), collapse = "\n"), fixed = TRUE))
})

test_that("the page opens with the crowns asked for", {
  skip_if_not_installed("plant")
  stand <- realise_stand(ff16_run(), side = 10, min_size = 2)
  file <- withr::local_tempfile(fileext = ".html")
  write_viewer(stand, file)
  html <- paste(readLines(file), collapse = "\n")
  expect_match(html, 'let crownStyle = "foliage";', fixed = TRUE)
  expect_false(grepl("__CROWNS__", html, fixed = TRUE))
  write_viewer(stand, file, crowns = "solid")
  expect_match(paste(readLines(file), collapse = "\n"),
               'let crownStyle = "solid";', fixed = TRUE)
  expect_error(write_viewer(stand, file, crowns = "lumpy"), "should be one of")
})

test_that("a stand of one tree sends its trees as arrays", {
  skip_if_not_installed("plant")
  stand <- realise_stand(ff16_run(), side = 10, min_size = 2)
  stand$trees <- stand$trees[1, ]
  stand$rows <- stand$rows[stand$rows$tree == 1, ]
  json <- as.character(bundle_json(stand))
  for (v in c("species", "x", "y", "birth", "frames", "offset")) {
    expect_match(json, sprintf('"%s":[', v), fixed = TRUE)
  }
})

test_that("each tree's rows sit together from its offset, one per frame", {
  skip_if_not_installed("plant")
  stand <- realise_stand(ff16_run(), side = 10, min_size = 2)
  data <- jsonlite::fromJSON(bundle_json(stand))
  tr <- data$trees
  for (j in c(1, 7, length(tr$frames))) {
    i <- tr$offset[j] + seq_len(tr$frames[j])
    expect_true(all(stand$rows$tree[i] == j))
    expect_equal(stand$rows$frame[i] - 1, tr$birth[j] + seq_len(tr$frames[j]) - 1)
  }
  expect_equal(tr$offset[-1], cumsum(tr$frames)[-length(tr$frames)])
})

test_that("a stand with no tree tall enough still prints and writes", {
  skip_if_not_installed("plant")
  stand <- realise_stand(ff16_run(), side = 5, min_size = 1000)
  expect_equal(nrow(stand$trees), 0)
  expect_output(print(stand), "up to 0 at once")
  file <- withr::local_tempfile(fileext = ".html")
  write_viewer(stand, file)
  expect_match(paste(readLines(file), collapse = "\n"), 'id="stand-data"', fixed = TRUE)
})
