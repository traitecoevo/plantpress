## Demo film: the two-species FF16 stand of make_demo.R, rendered in Blender.
## Usage: Rscript inst/examples/make_film.R [output.mp4]
## Needs Blender (https://www.blender.org); see ?plantpress::render_film.
library(plant)
library(plantpress)

out <- commandArgs(trailingOnly = TRUE)[1]
if (is.na(out)) out <- "ff16-two-species.mp4"

p <- default_parameters("FF16", quiet = TRUE)
p$max_patch_lifetime <- 100
p <- add_strategies(p, trait_matrix(c(0.0825, 0.2), "lma"),
                    birth_rate = c(20, 20))
results <- tidy(run(p, control = control(node_density_coordinate = "birth_date"),
                    record = "steps"))

stand <- realise_stand(results, side = 20)
render_film(stand, out)
message("Wrote ", out)
