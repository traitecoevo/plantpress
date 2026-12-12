## The Blender renderer reads only the bundle. These check that it reads the
## bundle as plantpress wrote it, and that it renders every model; they need
## Blender, so they are skipped where it is not installed (as on CI).

skip_if_no_blender <- function() {
  if (is.null(find_blender(required = FALSE))) skip("Blender is not installed")
}

## What the script should draw at whole and half frames (0-based t), from
## stand_long(): at whole frames each tree's sizes; between two of its frames,
## their mean; in the half frame before its first, its first sizes, half grown
## in; in the half frame after its last, unless the run ends there, its last
## sizes, half fallen.
drawn_expected <- function(stand) {
  long <- stand_long(stand)
  long$size <- long$height
  vars <- c("size", "stem_diameter", if (stand$meta$has_crown) "crown_scale")
  n_frames <- length(stand$times)
  at <- function(rows, t, grow = 1, fall = 0) {
    data.frame(t = t, tree = rows$tree, grow = grow, fall = fall, rows[vars])
  }
  long <- long[order(long$tree, long$frame), ]
  nxt <- c(long$tree[-1] == long$tree[-nrow(long)], FALSE)
  between <- long[nxt, ]
  between[vars] <- (long[nxt, vars] + long[which(nxt) + 1, vars]) / 2
  first <- long[!duplicated(long$tree) & long$frame > 1, ]
  last <- long[!duplicated(long$tree, fromLast = TRUE) & long$frame < n_frames, ]
  rbind(at(long, long$frame - 1), at(between, between$frame - 0.5),
        at(first, first$frame - 1.5, grow = 0.5),
        at(last, last$frame - 0.5, fall = 0.5))
}

test_that("the bundle file holds what the viewer embeds", {
  skip_if_not_installed("plant")
  stand <- realise_stand(ff16_run(), side = 10)
  file <- withr::local_tempfile(fileext = ".json")
  write_bundle_json(stand, file)
  expect_identical(paste(readLines(file), collapse = "\n"),
                   as.character(bundle_json(stand, colour_columns(stand))))
  expect_error(write_bundle_json(stand, file, colour_by = "no_such_column"),
               "Not in the stand")
})

test_that("Blender's script draws each tree at the sizes stand_long() gives", {
  skip_if_not_installed("plant")
  skip_if_no_blender()
  for (stand in list(realise_stand(ff16_run(), side = 10),
                     realise_stand(k93_run(), side = 20, min_size = 3))) {
    bundle <- withr::local_tempfile(fileext = ".json")
    dump <- withr::local_tempfile(fileext = ".csv")
    write_bundle_json(stand, bundle)
    status <- system2(find_blender(), shQuote(c(
      "-b", "--factory-startup", "--python", blender_script(), "--",
      "--stand", bundle, "--dump", dump)), stdout = FALSE, stderr = FALSE)
    expect_identical(status, 0L)
    drawn <- utils::read.csv(dump)
    expected <- drawn_expected(stand)
    key <- function(d) paste(d$t, d$tree)
    expect_setequal(key(drawn), key(expected))
    m <- match(key(expected), key(drawn))
    expect_identical(drawn$grow[m], expected$grow)
    expect_identical(drawn$fall[m], expected$fall)
    ## Within a step of the 16-bit packing.
    step <- function(v) (max(v) - min(v)) / 65535
    vars <- c("size", "stem_diameter", if (stand$meta$has_crown) "crown_scale")
    for (v in vars) {
      expect_lte(max(abs(drawn[[v]][m] - expected[[v]])), step(expected[[v]]))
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

test_that("render_film() asks for a folder rather than a frame pattern", {
  skip_if_not_installed("plant")
  stand <- realise_stand(k93_run(), side = 20, min_size = 3)
  expect_error(render_film(stand, file.path(tempdir(), "frame-####")),
               "Give a folder")
})

test_that("Blender can be named by a command on the path", {
  path <- find_blender(required = FALSE)
  skip_if(is.null(path), "Blender is not installed")
  withr::local_envvar(PATH = paste(dirname(path),
                                   Sys.getenv("PATH"), sep = .Platform$path.sep))
  expect_identical(unname(find_blender(basename(path))), unname(Sys.which(basename(path))))
})
