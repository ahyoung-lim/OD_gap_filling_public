# ==============================================================================
# FIG 3 as printed: panel a (regional annual cases and trends,
# fig3a_stacked_bar_MI.R) above panel b (per-country growth rates, fig3b_aroc_MI.R)
# ==============================================================================
# Runs the two panel scripts in separate environments (each also writes its own
# panel PNG and source data, as when run on its own) and stacks their plot
# objects with assemble_panels(). The sizes passed below are those of the
# ggsave() calls in the two panel scripts.
#
# Usage:  Rscript script/fig3_assemble.R
# Output: output/figures/fig3.pdf (vector, for submission), output/figures/fig3.png
# ==============================================================================

source("functions/fn_assemble_panels.R")
if (!interactive()) pdf(NULL)

env_a <- new.env()
source("script/fig3a_stacked_bar_MI.R", local = env_a)
env_b <- new.env()
source("script/fig3b_aroc_MI.R", local = env_b)

assemble_panels(env_a$fig3a, env_b$p,
  w_top = 15, h_top = 9, w_bot = 14, h_bot = 8,
  file_stem = "output/figures/fig3"
)
