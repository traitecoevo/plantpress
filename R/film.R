#' Render a stand as a film, or a still, in Blender
#'
#' Writes the stand's renderer bundle ([write_stand_json()]) and runs
#' plantpress's Blender script on it headless. The script builds the stand as
#' the 3D viewer draws it, from the same bundle: each crown as clusters of
#' foliage inside the species' crown outline (or, with `crowns = "solid"`, as
#' the outline itself), scaled to each tree's size, coloured by species and
#' shaded by the light it gets; a tree grows in when it first passes the size
#' threshold and falls when it dies. The camera turns slowly about the patch,
#' and copies of the patch surround it, which join without a seam because
#' positions were drawn on a torus. Model time runs evenly through the film.
#'
#' Blender is not an R dependency: install it from <https://www.blender.org>
#' (on macOS, `brew install --cask blender`). It is looked for in the
#' `plantpress.blender` option, then the `BLENDER` environment variable, then
#' on the path, then where the macOS app installs. The script is
#' `system.file("blender", "stand_film.py", package = "plantpress")`, and runs
#' without R too; `--help` lists its options, and run without `-b` it opens the
#' stand in Blender's own window to look around and scrub through time.
#'
#' @param stand A `plantpress_stand` from [realise_stand()].
#' @param file The film (`.mp4`), a folder for its frames as PNG files, or
#'   with `still`, a `.png`.
#' @param still Render only the frame at this model time (years).
#' @param years The span of model time the film covers, as `c(from, to)`; by
#'   default the whole run.
#' @param seconds,fps The film's length and frame rate.
#' @param resolution Width and height in pixels.
#' @param engine Blender's real-time engine (`"eevee"`, quick) or its path
#'   tracer (`"cycles"`, slower and softer).
#' @param samples Render samples per pixel.
#' @param colour What colours the trees: `"species"` (each species' colour,
#'   darkened in the shade), `"light"` (the light a crown gets), `"height"`, or
#'   any numeric column of the stand's rows, such as `"net_mass_production_dt"`.
#' @param crowns `"foliage"`, each crown drawn as clusters shaded by the light
#'   at their height, or `"solid"`, the crown outline, one colour per tree
#'   shaded by the light at its centre.
#' @param orbit Degrees the camera turns about the stand over the film.
#' @param tiles Rings of copies of the patch around it; 0 for the patch alone.
#' @param label Show the year in the corner.
#' @param blender Path to Blender; see Details.
#' @param quiet Hide Blender's progress output.
#' @return `file`, invisibly.
#' @export
render_film <- function(stand, file, still = NULL, years = NULL, seconds = 20,
                        fps = 24, resolution = c(1920, 1080),
                        engine = c("eevee", "cycles"), samples = 32,
                        colour = "species", crowns = c("foliage", "solid"),
                        orbit = 60, tiles = 2, label = TRUE, blender = NULL,
                        quiet = TRUE) {
  engine <- match.arg(engine)
  crowns <- match.arg(crowns)
  if (!inherits(stand, "plantpress_stand")) {
    stop("render_film() draws a plantpress_stand, from realise_stand()",
         call. = FALSE)
  }
  if (grepl("#", basename(file), fixed = TRUE)) {
    stop("Give a folder for the frames, not a pattern: ", file, call. = FALSE)
  }
  blender <- find_blender(blender)
  extra <- setdiff(colour, c("species", "light", "height"))
  bundle <- tempfile(fileext = ".json")
  on.exit(unlink(bundle))
  write_stand_json(stand, bundle, colour_by = stats::setNames(extra, extra))
  args <- c("-b", "--factory-startup", "--python", blender_script(), "--",
            "--stand", bundle, "--out", normalizePath(file, mustWork = FALSE),
            "--seconds", seconds, "--fps", fps,
            "--resolution", paste(resolution, collapse = "x"),
            "--engine", engine, "--samples", samples, "--colour", colour,
            "--crowns", crowns,
            "--orbit", orbit, "--tiles", tiles,
            if (!is.null(still)) c("--still", still),
            if (!is.null(years)) c("--years", years),
            if (!label) "--no-label")
  ## system2() passes its arguments to the shell unquoted.
  status <- system2(blender, shQuote(args), stdout = if (quiet) FALSE else "",
                    stderr = if (quiet) FALSE else "")
  if (status != 0 || !file.exists(file)) {
    stop("Blender did not write ", file, " (exit status ", status,
         "); rerun with quiet = FALSE to see its output.", call. = FALSE)
  }
  invisible(file)
}

#' The path of plantpress's Blender script
#'
#' For running the script by hand: `blender -b --python <script> -- --stand
#' stand.json --out film.mp4`, with the bundle from [write_stand_json()].
#'
#' @return The path of `stand_film.py`.
#' @export
blender_script <- function() {
  system.file("blender", "stand_film.py", package = "plantpress", mustWork = TRUE)
}

## Blender, from the argument, the option, the environment, the path, or the
## macOS app; NULL when `required` is FALSE and none is found.
find_blender <- function(blender = NULL, required = TRUE) {
  if (!is.null(blender)) {
    ## A command name on the path, or a path.
    found <- Sys.which(blender)
    if (!nzchar(found) && !file.exists(blender)) {
      stop("No Blender at ", blender, call. = FALSE)
    }
    blender <- if (nzchar(found)) found else blender
  }
  candidates <- c(blender, getOption("plantpress.blender"),
                  Sys.getenv("BLENDER"), Sys.which("blender"),
                  "/Applications/Blender.app/Contents/MacOS/Blender")
  found <- candidates[nzchar(candidates) & file.exists(candidates)]
  if (length(found) > 0) return(unname(found[1]))
  if (!required) return(NULL)
  stop("Blender was not found. Install it from https://www.blender.org, or ",
       "give its path as `blender` or options(plantpress.blender = ).",
       call. = FALSE)
}
