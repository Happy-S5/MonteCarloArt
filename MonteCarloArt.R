# Monte Carlo "UFO Spaghetti Plot" (ggplot2)
# Recreates the saucer-like silhouette by layering many noisy trajectories
# inside an elliptical envelope + a smaller dome envelope, with a speckled background.

library(tidyverse)

set.seed(7)

# ---- Canvas / background "stars" ----
n_stars <- 1200
stars <- tibble(
  x = runif(n_stars),
  y = runif(n_stars),
  s = runif(n_stars, 0.2, 2.0)
)

# ---- Saucer envelope (ellipse thickness as a function of x) ----
B  <- 900   # number of Monte Carlo paths (disc)
T  <- 140   # points per path
xg <- seq(0.12, 0.88, length.out = T)

center_y <- 0.58
half_thick <- 0.12 * sqrt(pmax(0, 1 - ((xg - 0.5) / 0.38)^2))

# Helper: make one "path" within an envelope
make_path <- function(x, center_y, half_thick, step_sd, alpha_scale = 0.75) {
  u <- pmin(1, pmax(-1, rnorm(1, 0, 0.45)))  # draw baseline offset
  baseline <- center_y + u * half_thick * alpha_scale
  
  steps <- rnorm(length(x), 0, step_sd)
  rw <- cumsum(steps)
  rw <- rw - mean(rw)
  
  # scale noise by local thickness (more room -> more wiggle)
  scale <- 0.10 + 0.90 * (half_thick / max(half_thick))
  y <- baseline + rw * scale
  
  # clip inside envelope to get a sharp silhouette edge
  y <- pmin(center_y + half_thick, pmax(center_y - half_thick, y))
  tibble(x = x, y = y)
}

disc_paths <- map_dfr(seq_len(B), \(i) {
  make_path(xg, center_y, half_thick, step_sd = 0.003) %>%
    mutate(sim = i, part = "disc")
})

# ---- Dome envelope (small ellipse on top) ----
B2  <- 250
T2  <- 90
xg2 <- seq(0.43, 0.62, length.out = T2)

dome_center_y <- 0.69
dome_half <- 0.06 * sqrt(pmax(0, 1 - ((xg2 - 0.525) / 0.095)^2))

dome_paths <- map_dfr(seq_len(B2), \(i) {
  make_path(xg2, dome_center_y, dome_half, step_sd = 0.0025, alpha_scale = 0.65) %>%
    mutate(sim = i, part = "dome")
})

# Underside edge line (slightly below lower envelope)
underside <- tibble(
  x = xg,
  y = center_y - half_thick * 1.02
)

# ---- Plot ----
ggplot() +
  # background
  geom_point(data = stars, aes(x, y, size = s), alpha = 0.12, shape = 16) +
  scale_size_identity() +
  # spaghetti (disc + dome)
  geom_path(data = disc_paths, aes(x, y, group = sim), alpha = 0.04, linewidth = 0.25) +
  geom_path(data = dome_paths, aes(x, y, group = sim), alpha = 0.05, linewidth = 0.25) +
  # underside edge
  geom_path(data = underside, aes(x, y), linewidth = 2, alpha = 0.65) +
  # styling
  coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = "lightblue", color = NA),
    panel.background = element_rect(fill = "lightblue", color = NA)
  )