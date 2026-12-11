## The Blender renderer reads only the bundle. These check that it reads the
## bundle as plantpress wrote it, and that it renders every model; they need
## Blender, so they are skipped where it is not installed (as on CI).

skip_if_no_blender <- function() {
  if (is.null(find_blender(required = FALSE))) skip("Blender is not installed")
}

test_that("the bundle file holds what the viewer embeds", {
  skip_if_not_installed("plant")
  stand <- realise_stand(ff16_run(), side = 10)
  file <- withr::local_tempfile(fileext = ".json")
  write_stand_json(stand, file)
  expect_identical(paste(readLines(file), collapse = "\n"),
                   as.character(stand_json(stand, colour_columns(stand))))
  expect_error(write_stand_json(stand, file, colour_by = "no_such_column"),
               "Not in the stand")
})

test_that("Blender's script draws each tree at the sizes stand_long() gives", {
  skip_if_not_installed("plant")
  skip_if_no_blender()
  for (stand in list(realise_stand(ff16_run(), side = 10),
                     realise_stand(k93_run(), side = 20, min_size = 3))) {
    bundle <- withr::local_tempfile(fileext = ".json")
    dump <- withr::local_tempfile(fileext = ".csv")
    write_stand_json(stand, bundle)
    status <- system2(find_blender(), shQuote(c(
      "-b", "--factory-startup", "--python", blender_script(), "--",
      "--stand", bundle, "--dump", dump)), stdout = FALSE, stderr = FALSE)
    expect_identical(status, 0L)
    drawn <- utils::read.csv(dump)
    long <- stand_long(stand)
    expect_identical(nrow(drawn), nrow(long))
    m <- match(paste(long$frame, long$tree), paste(drawn$frame, drawn$tree))
    expect_false(anyNA(m))
    ## Within half a step of the 16-bit packing.
    step <- function(v) (max(v) - min(v)) / 65535
    expect_lte(max(abs(drawn$size[m] - long$height)), step(long$height))
    expect_lte(max(abs(drawn$stem_diameter[m] - long$stem_diameter)),
               step(long$stem_diameter))
    if (stand$meta$has_crown) {
      expect_lte(max(abs(drawn$crown_scale[m] - long$crown_scale)),
                 step(long$crown_scale))
    }
  }
})

test_that("Blender renders a still of each model", {
  skip_if_not_installed("plant")
  skip_if_no_blender()
  stands <- list(ff16 = realise_stand(ff16_run(), side = 10),
                 tf24 = realise_stand(tf24_run(), side = 10, min_size = 1),
                 k93 = realise_stand(k93_run(), side = 20, min_size = 3))
  for (stand in stands) {
    file <- withr::local_tempfile(fileext = ".png")
    render_film(stand, file, still = max(stand$times) / 2,
                resolution = c(160, 90), samples = 1, tiles = 0)
    expect_gt(file.size(file), 1000)
  }
  file <- withr::local_tempfile(fileext = ".png")
  render_film(stands$ff16, file, still = 20, resolution = c(160, 90),
              samples = 1, colour = "net_mass_production_dt")
  expect_gt(file.size(file), 1000)
})

test_that("render_film() refuses a colour the stand does not carry", {
  skip_if_not_installed("plant")
  skip_if_no_blender()
  stand <- realise_stand(k93_run(), side = 20, min_size = 3)
  expect_error(render_film(stand, tempfile(fileext = ".png"), still = 1,
                           colour = "area_leaf"),
               "Not in the stand")
})

test_that("a Blender that is not there is reported", {
  expect_error(find_blender("/no/such/blender"), "No Blender at")
})
