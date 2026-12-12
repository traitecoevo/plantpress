## Demo: the two-species FF16 stand of make_demo.R as a 5 x 5 mosaic of
## patches, each at its own age since disturbance, followed for the run's
## 100 years as patches are disturbed and regrow.
## Usage: Rscript inst/examples/make_landscape.R [output.html]
library(plant)
library(plantpress)

out <- commandArgs(trailingOnly = TRUE)[1]
if (is.na(out)) out <- "ff16-landscape.html"

p <- default_parameters("FF16", quiet = TRUE)
p$max_patch_lifetime <- 100
p <- add_strategies(p, trait_matrix(c(0.0825, 0.2), "lma"),
                    birth_rate = c(20, 20))
results <- tidy(run(p, control = control(node_density_coordinate = "birth_date"),
                    record = "steps"))

landscape <- realise_landscape(results, patches = 5, side = 20)
print(landscape)
write_viewer(landscape, out, title = "Pioneer to successor, patch by patch")
message("Wrote ", out)
