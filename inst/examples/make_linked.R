## Demo: a linked landscape of two TF24 patches under the same storms, a ridge
## on shallow soil three times the area of the gully below it, which takes the
## water the ridge's surface cannot hold (plant's own example of a landscape,
## followed for 30 years). The gully's trees grow on the ridge's runoff.
## Usage: Rscript inst/examples/make_linked.R [output.html]
library(plant)
library(plantpress)

out <- commandArgs(trailingOnly = TRUE)[1]
if (is.na(out)) out <- "tf24-linked.html"

years <- 30
p <- default_parameters("TF24", quiet = TRUE)
p$max_patch_lifetime <- years
p <- add_strategies(p, trait_matrix(0.0825, "lma"), birth_rate = 20)
storms <- events(rainfall_pulse(time = seq(0.25, years, by = 0.25), depth = 0.03))
shallow <- Environment("TF24")
shallow$set_soil_layer_widths(c(0.05, 0.1, 0.15, 0.2, 0.25))
ctl <- control(node_density_coordinate = "birth_date")
land <- landscape(
  list(ridge = scenario(p, shallow, control = ctl, events = storms),
       gully = scenario(p, Environment("TF24"), control = ctl, events = storms)),
  flow("ridge", "gully", "resource"), area = c(3, 1))
res <- run(land, record = "steps")

landscape <- realise_landscape(res, side = 20, layout = matrix(c("ridge", "gully"), 1))
print(landscape)
write_viewer(landscape, out, title = "A ridge sheds its storms to the gully below")
message("Wrote ", out)
