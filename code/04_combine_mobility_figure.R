#########################################################################
# Figure 5: intragenerational (A, C) and intergenerational (B, D) mobility
# estimates across linkage algorithms, built from the raked estimates that
# 02_intragenerational_mobility.Rmd and 03_intergenerational_mobility.Rmd
# write to out/.
#
# Inputs:  out/rake_estimates_intragenerational.csv
#          out/rake_estimates_intergenerational.csv
# Output:  figures/fig5_linkage_panels.png
#
# The published Figure 5 (fig5_linkage.png in the Overleaf project) is this
# image with the row labels ("Transition Probabilities", "Rank-Rank Slopes")
# and the two direction-of-bias arrows added in Lucid.
#
# Design: one algorithm order in every panel (IPUMS MLP, ABE NYSIIS, ABE
# Exact); no mean lines; rank-rank slopes as decimals; one shared legend
# for the ABE variants. IPUMS MLP is the black triangle and is identified
# by its x-axis label, so it is left out of the legend.
#########################################################################

library(here)
source(here("code", "helpers.R"))

alg_levels <- c("IPUMS MLP", "ABE NYSIIS", "ABE Exact")
type_colors <- c("IPUMS MLP" = "black", "Conservative" = "#D55E00", "Standard" = "#56B4E9")
type_shapes <- c("IPUMS MLP" = 24, "Conservative" = 21, "Standard" = 23)

label_estimates <- function(d) {
  d %>%
    filter(weighting == "Raked") %>%
    mutate(
      algorithm_cat = factor(case_when(
        algorithm %in% c("exact_conservative", "exact_standard")   ~ "ABE Exact",
        algorithm %in% c("nysiis_conservative", "nysiis_standard") ~ "ABE NYSIIS",
        algorithm == "mlp"                                         ~ "IPUMS MLP"), levels = alg_levels),
      type = case_when(
        algorithm %in% c("exact_conservative", "nysiis_conservative") ~ "Conservative",
        algorithm %in% c("exact_standard", "nysiis_standard")         ~ "Standard",
        algorithm == "mlp"                                            ~ "IPUMS MLP"),
      lo = estimate - 1.96 * se,
      hi = estimate + 1.96 * se)
}

panel <- function(d, ylab, title, ylim, percent = FALSE) {
  ggplot(d, aes(x = algorithm_cat, y = estimate, ymin = lo, ymax = hi, color = type, shape = type)) +
    geom_pointrange(fill = "white", size = 1, position = position_dodge2(0.2)) +
    theme_cowplot() +
    labs(x = "Algorithm", y = ylab, title = title) +
    scale_color_manual(values = type_colors, breaks = c("Conservative", "Standard"), name = "ABE variants:") +
    scale_shape_manual(values = type_shapes, breaks = c("Conservative", "Standard"), name = "ABE variants:") +
    scale_y_continuous(labels = if (percent) scales::percent else scales::label_number(accuracy = 0.1),
                       limits = ylim) +
    theme(legend.position = "bottom")
}

intra <- fread(here("out", "rake_estimates_intragenerational.csv")) %>% label_estimates()
inter <- fread(here("out", "rake_estimates_intergenerational.csv")) %>% label_estimates()

p_a <- panel(intra %>% filter(outcome != "Rank-rank slope"),
             "Upward Mobility \n (Bottom 20% → Top 20%)", "Intragenerational Mobility: Bottom-to-Top", c(0, .03), percent = TRUE)
p_b <- panel(inter %>% filter(outcome != "Rank-rank slope"),
             "Upward Mobility \n (Father Bottom 20% → Son Top 20%)", "Intergenerational Mobility: Bottom-to-Top", c(0, .07), percent = TRUE)
p_c <- panel(intra %>% filter(outcome == "Rank-rank slope"),
             "Rank-Rank Slope", "Intragenerational Mobility: Rank-Rank Slope", c(0, .5))
p_d <- panel(inter %>% filter(outcome == "Rank-rank slope"),
             "Rank-Rank Slope", "Intergenerational Mobility: Rank-Rank Slope", c(0, .5))

shared_legend <- cowplot::get_plot_component(
  p_a + theme(legend.text = element_text(size = 13), legend.title = element_text(size = 13),
              legend.justification = "center", legend.box.just = "center"),
  "guide-box-bottom", return_all = TRUE)
legend_row <- cowplot::ggdraw() + cowplot::draw_grob(shared_legend, x = 0.5, y = 0.5, hjust = 0.5, vjust = 0.5, halign = 0.5, valign = 0.5)

panels <- cowplot::plot_grid(
  p_a + theme(legend.position = "none"), p_b + theme(legend.position = "none"),
  p_c + theme(legend.position = "none"), p_d + theme(legend.position = "none"),
  ncol = 2, labels = c("A", "B", "C", "D"))

fig5 <- cowplot::plot_grid(panels, legend_row, ncol = 1, rel_heights = c(1, 0.06))

ggsave(plot = fig5, filename = here("figures", "fig5_linkage_panels.png"),
       width = 12, height = 9.77, dpi = 300, bg = "white")
