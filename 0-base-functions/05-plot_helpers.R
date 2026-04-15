################################################################################
# @Description - Defines shared plot helper utilities including legend sizing,
#   treatment arm color palettes ("Favors" variant), and a reusable legend
#   grob for multi-panel figure layouts.
################################################################################
#' Enlarge legend text and key size on a ggplot
#'
#' @param plt A ggplot object.
#' @return The ggplot with enlarged legend text (14pt), title (16pt), and
#'   key size (1 cm).
make_legend_bigger = function(plt) {
  plt + 
    theme(legend.text = element_text(size = 14),
          legend.title = element_text(size = 16),
          legend.key.size = unit(1, "cm"))
}

favors_tr_color_pal = c("Favors SP" = "#E2856E", "Favors DP" = "#7AAEBD", "Favors DP+SP" = "#7774A0")
tr_legend_plot = ggplot(
  data.frame(Treatment = factor(names(favors_tr_color_pal), levels = names(favors_tr_color_pal)),
             x = seq_along(favors_tr_color_pal), y = seq_along(favors_tr_color_pal)),
  aes(x = x, y = y, fill = Treatment)) +
  geom_col() +
  scale_fill_manual(values = favors_tr_color_pal) +
  labs(fill = "") +
  theme(legend.position = "bottom")

tr_legend_grob = ggplotGrob(tr_legend_plot)
tr_legend = tr_legend_grob$grobs[[grep("guide-box-bottom", tr_legend_grob$layout$name)[1]]]