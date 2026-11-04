# ==============================================================================
# assemble_panels(): stack two figure parts (panel a above panel b) into one
# print figure and save it as a vector PDF plus a PNG preview.
# ==============================================================================
# The two parts keep their own layout and font sizes; the lower part is scaled
# to the width of the upper one. The figure is meant to be printed at the
# largest size that fits the journal limits (max_width_cm wide, max_height_cm
# high), and the panel letters are sized so that they are label_pt (bold Arial)
# at that printed size.
#
# Arguments
#   top, bottom      ggplot / grob objects (e.g. patchwork or cowplot output)
#   w_top, h_top     size (in) at which `top` was designed
#   w_bot, h_bot     size (in) at which `bottom` was designed
#   file_stem        output path without extension (.pdf and .png are written)
# Returns (invisibly) the canvas size and the printed size in cm.
# ==============================================================================

assemble_panels <- function(top, bottom, w_top, h_top, w_bot, h_bot, file_stem,
                            max_width_cm = 18, max_height_cm = 17, label_pt = 8,
                            png_dpi = 300) {
  W <- max(w_top, w_bot)
  ht <- h_top * W / w_top
  hb <- h_bot * W / w_bot
  H <- ht + hb
  print_w_cm <- min(max_width_cm, max_height_cm * W / H)
  shrink <- (print_w_cm / 2.54) / W
  fig <- cowplot::plot_grid(
    top, bottom, ncol = 1, rel_heights = c(ht, hb),
    labels = c("a", "b"), label_size = label_pt / shrink, label_fontface = "bold",
    label_fontfamily = "Arial", hjust = 0, vjust = 1, label_x = 0.005
  )
  ggplot2::ggsave(paste0(file_stem, ".pdf"), fig, width = W, height = H, units = "in", device = grDevices::cairo_pdf)
  ggplot2::ggsave(paste0(file_stem, ".png"), fig, width = W, height = H, units = "in", dpi = png_dpi, bg = "white")
  cat(sprintf("wrote %s.pdf/.png: printed %.1f x %.1f cm (canvas %.1f x %.1f in, reduced to %.0f%%)\n",
              file_stem, print_w_cm, print_w_cm * H / W, W, H, 100 * shrink))
  invisible(list(canvas_in = c(W, H), print_cm = c(print_w_cm, print_w_cm * H / W)))
}
