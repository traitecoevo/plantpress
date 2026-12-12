#' Write a stand or a landscape as an interactive 3D page
#'
#' Writes one self-contained HTML file: the three.js viewer with the realised
#' stand or landscape embedded. It opens straight from disk (three.js loads from a
#' CDN, so it needs a network connection), and can be emailed, embedded in a
#' Quarto page or published.
#'
#' Each crown is drawn as clusters of foliage inside the model's crown outline,
#' shaded by the stand's light at each cluster's height, or, as the page's
#' Crowns switch chooses, as the solid outline itself, one colour per tree
#' shaded by the light at its centre. A landscape is drawn with level of
#' detail: patches near the camera show every tree, and those further off only
#' the taller trees, as the crown's solid outline, casting no shadow.
#'
#' @param stand A `plantpress_stand` from [realise_stand()], or a
#'   `plantpress_landscape` from [realise_landscape()].
#' @param file Path of the HTML file to write.
#' @param title Page title. By default, "Stand through time" or "Landscape
#'   through time".
#' @param standalone Wrap the page in its own `<html>` document, so it opens
#'   from disk. `FALSE` writes the bare fragment, for hosts that supply the
#'   document (such as a claude.ai artifact).
#' @param colour_by Further state variables the viewer can colour trees by, as
#'   a named character vector of columns of `stand$rows` (every state variable
#'   from plant and [plant::expand_state()]) with the names as button labels.
#'   Each adds two bytes per tree per frame to the page. The default offers
#'   growth (`net_mass_production_dt`) and leaf area (`area_leaf`) where the
#'   model has them; K93 has neither.
#' @param crowns How the page first draws crowns: `"foliage"` (clusters
#'   inside the crown outline) or `"solid"` (the outline itself). The page
#'   switches between them; a model without crowns ignores this.
#' @return `file`, invisibly.
#' @export
write_viewer <- function(stand, file, title = NULL, standalone = TRUE,
                         colour_by = NULL, crowns = c("foliage", "solid")) {
  crowns <- match.arg(crowns)
  if (is.null(title)) {
    title <- if (is_landscape(stand)) "Landscape through time" else "Stand through time"
  }
  colour_by <- colour_columns(stand, colour_by)
  template <- system.file("viewer", "viewer.html", package = "plantpress",
                          mustWork = TRUE)
  html <- paste(readLines(template, warn = FALSE), collapse = "\n")
  ## A "</" inside the data would close its <script> element.
  json <- gsub("</", "<\\/", bundle_json(stand, colour_by), fixed = TRUE)
  ## Fixed tokens first, so a title or the data cannot hold one.
  html <- splice(html, "__CROWNS__", crowns)
  html <- splice(html, "__STAND_TITLE__", title)
  html <- splice(html, "__STAND_DATA__", json)
  if (standalone) {
    html <- paste0("<!doctype html>\n<html lang=\"en\">\n<head>\n",
                   "<meta charset=\"utf-8\">\n",
                   "<meta name=\"viewport\" content=\"width=device-width, ",
                   "initial-scale=1, viewport-fit=cover\">\n</head>\n<body>\n",
                   html, "\n</body>\n</html>")
  }
  writeLines(html, file)
  invisible(file)
}

#' Write a stand's renderer bundle
#'
#' Writes the data the 3D viewer embeds as a JSON file of its own, for other
#' renderers: [render_film()]'s Blender script reads it. It holds the frame
#' times, the light profile, each species' crown outline, each tree's position
#' and visible frames, and its drawn sizes at every frame as 16-bit integers
#' spanning each variable's range (see [write_viewer()] for the size it
#' reaches). [stand_long()] gives the same rows at full precision. A
#' landscape's bundle holds each of its stands' bundles, with the landscape's
#' species and each stand's mapping into them, the patches, the disturbances
#' and, for a mosaic, the run's patch-age density.
#'
#' @inheritParams write_viewer
#' @param file Path of the JSON file to write.
#' @return `file`, invisibly.
#' @export
write_stand_json <- function(stand, file, colour_by = NULL) {
  writeLines(bundle_json(stand, colour_columns(stand, colour_by)), file)
  invisible(file)
}

## The state variables a renderer can colour trees by, named by their labels:
## by default growth and leaf area, where the model has them.
colour_columns <- function(stand, colour_by = NULL) {
  if (is_landscape(stand)) stand <- stand$stands[[1]]
  if (is.null(colour_by)) {
    colour_by <- c(Growth = "net_mass_production_dt", `Leaf area` = "area_leaf")
    colour_by <- colour_by[colour_by %in% names(stand$rows)]
  }
  missing <- setdiff(colour_by, names(stand$rows))
  if (length(missing) > 0) {
    stop("Not in the stand: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  if (is.null(names(colour_by))) names(colour_by) <- colour_by
  names(colour_by)[names(colour_by) == ""] <- colour_by[names(colour_by) == ""]
  colour_by
}

## Replace every occurrence of token, taking value literally (sub() would read
## backslashes in it as escapes).
splice <- function(text, token, value) {
  parts <- strsplit(paste0(text, "\x01"), token, fixed = TRUE)[[1]]
  out <- paste(parts, collapse = value)
  substr(out, 1, nchar(out) - 1)
}

## The viewer's contract. Frames are 0-based. Each tree's visible frames are
## one unbroken run, stored contiguously in the row arrays from `offset`, in
## frame order. Per-row values are 16-bit integers spanning the variable's
## range: `size` (the model's size state, in its own units) and `stem_diameter`
## (m) always, and `crown_scale` (m) for a model with crowns
## (`meta$has_crown`), whose species then carry the crown outline (`profile`)
## and the foliage clusters inside it (`clusters`, from foliage_clusters()).
## `colour` lists the extra variables offered as colours. The light profile,
## over the model's size, is row-major, one row per frame.
stand_bundle <- function(stand, colour_by = character(0)) {
  tr <- stand$trees
  r <- stand$rows
  n <- tabulate(r$tree, nrow(tr))
  crowned <- isTRUE(stand$meta$has_crown)
  drawn <- c(size = "height", if (crowned) c(crown_scale = "crown_scale"),
             stem_diameter = "stem_diameter")
  x <- list(
    meta = stand$meta,
    times = stand$times,
    species = species_bundle(stand$species, if (crowned) stand$crowns),
    ## I() keeps a stand of one tree as arrays under auto_unbox.
    trees = lapply(list(species = match(tr$species, stand$species$id) - 1L,
                        x = tr$x, y = tr$y, birth = tr$birth_frame - 1L,
                        frames = n, offset = cumsum(n) - n), I),
    rows = lapply(drawn, function(v) pack_u16(r[[v]])),
    colour = lapply(seq_along(colour_by), function(i) {
      c(list(label = names(colour_by)[i], column = unname(colour_by[i])),
        pack_u16(r[[colour_by[i]]]))
    }),
    light = stand$light)
  x
}

## Species as a renderer reads them: each with its crown's outline and the
## foliage clusters inside it, if it has a crown.
species_bundle <- function(species, crowns = NULL) {
  lapply(seq_len(nrow(species)), function(k) {
    out <- as.list(species[k, ])
    if (!is.null(crowns)) {
      out$profile <- crowns[[k]]$profile
      out$clusters <- crowns[[k]]$clusters
    }
    out
  })
}

## A stand's bundle, or a landscape's (landscape_bundle()), as JSON.
bundle_json <- function(x, colour_by = character(0)) {
  b <- if (is_landscape(x)) landscape_bundle(x, colour_by) else stand_bundle(x, colour_by)
  jsonlite::toJSON(b, digits = I(4), na = "null", auto_unbox = TRUE,
                   matrix = "rowmajor")
}

is_landscape <- function(x) inherits(x, "plantpress_landscape")

## Values as 16-bit integers spanning their range (min + q * scale), base64.
## Net production, for one, is negative in deep shade. The JSON carries four
## significant digits, so min is rounded down and scale up to four before
## packing: the numbers written are then the ones packed with, and a reader
## loses only the packing's half step.
pack_u16 <- function(v) {
  if (length(v) == 0) return(list(min = 0, scale = 0, data = ""))
  lo <- signif_toward(min(v), floor)
  scale <- signif_toward((max(v) - lo) / 65535, ceiling)
  q <- if (scale > 0) as.integer(round((v - lo) / scale)) else integer(length(v))
  list(min = lo, scale = scale,
       data = jsonlite::base64_enc(writeBin(q, raw(), size = 2, endian = "little")))
}

## x to `digits` significant digits, rounded by `direction` (floor or ceiling).
signif_toward <- function(x, direction, digits = 4) {
  if (x == 0) return(0)
  unit <- 10^(floor(log10(abs(x))) - digits + 1)
  signif(direction(x / unit) * unit, digits)
}
