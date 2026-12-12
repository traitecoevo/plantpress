## Crown geometry for drawing. The crown's shape is the model's, read from
## plant::canopy_profile(); only its size at a given leaf area density is
## decided here.

## The crown's outline is a solid of revolution whose horizontal cross-section
## at height z holds the plant's leaf area at that height, q(z, H), at a fixed
## leaf area per crown volume `lad`. With q the density in relative height u =
## z / H, which integrates to one over the crown, its radius at u is
## crown_scale * sqrt(q(u)), and crown_scale is fixed by the crown holding all
## the plant's leaf area.
crown_scale <- function(area_leaf, height, lad = 1) {
  sqrt(area_leaf / (pi * lad * height))
}

## Each species' crown, for a run's strategies. The foliage is drawn under a
## seed of its own, so it depends on the species alone: every stand of a
## landscape carries the same clusters, and a stand's own random numbers (its
## sample and positions) are untouched.
species_crowns <- function(strategies, control = NULL) {
  with_seed(FOLIAGE_SEED, lapply(strategies, species_crown, control = control))
}
FOLIAGE_SEED <- 1L

## A species' crown, from the model: its outline as relative radius against u,
## drawn down to the height that holds 95% of the leaf area (below it the
## profile is a long, near-empty tail that reads as a funnel); its widest
## relative radius; eta_c, the leaf-area-weighted mean of u in the Yokozawa
## profile; and the foliage clusters drawn inside it (foliage_clusters()).
## `control` is the run's, which sets the shading model. Draws random numbers
## for the clusters; species_crowns() seeds them.
species_crown <- function(strategy, control = NULL, n = 33, clusters = 24) {
  fine <- plant::canopy_profile(strategy, seq(0, 1, by = 0.0005), control)
  p <- fine$profile
  ## Q is the leaf area above u, falling from 1 to 0.
  u_base <- p$u[max(which(p$Q >= 0.95))]
  u <- u_base + (1 - u_base) * (1 - cos(seq(0, pi, length.out = n))) / 2
  outline <- plant::canopy_profile(strategy, u, control)$profile
  widest <- sqrt(max(p$q))
  list(profile = list(u = c(u_base, u), r = c(0, sqrt(outline$q))),
       widest = widest, eta_c = fine$eta_c,
       clusters = foliage_clusters(p, u_base, widest, clusters))
}

## The crown's foliage as n clusters inside its outline, in the outline's units
## (u up; r, and the cluster radius s, in units of crown_scale): cluster i sits
## within the ith of n equal shares of the drawn leaf area, so their heights
## follow q, towards the outline's surface at that height, at an angle a
## stepped by the golden angle. `tone` varies each cluster's shade. Renderers
## scale a cluster by crown_scale alone, so it stays round in any crown.
foliage_clusters <- function(profile, u_base, widest, n) {
  i <- seq_len(n)
  drawn <- profile$u >= u_base
  Q <- 0.95 * (i - stats::runif(n)) / n
  u <- stats::approx(profile$Q[drawn], profile$u[drawn], Q, ties = mean)$y
  s <- widest * (0.2 + 0.12 * stats::runif(n))
  outline <- sqrt(stats::approx(profile$u, profile$q, u)$y)
  r <- pmax(0, outline * (0.6 + 0.4 * sqrt(stats::runif(n))) - 0.4 * s)
  a <- (i * 2.39996 + stats::runif(n, -0.5, 0.5)) %% (2 * pi)
  list(u = u, r = r, a = a, s = s, tone = 0.92 + 0.16 * stats::runif(n))
}
