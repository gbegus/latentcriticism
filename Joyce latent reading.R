# latent_reading_plots.R
# ======================
# Renders the paper figures from the CSVs written by latent_reading_figures.py.
# Run in the directory containing the CSVs. Requires: tidyverse.
#
# CSV manifest (written by the Python script):
#   blend_axis_long.csv     blend, model, layer, t, off, parent_cos
#   blend_cosine_long.csv   blend, model, layer, candidate, role, cos
#   blend_summary.csv       blend, model, parent1, parent2, freq_p1, freq_p2,
#                           t11, off11, t12, off12, parent_cos11,
#                           parent_cos12, leader11, leader12, control_flag,
#                           degenerate
#   functional_measures.csv blend, model, candidate, role, attested_n,
#                           cost_bits_per_token, next_entropy_bits, next_top1
#   nonce_axis.csv          blend, model, nonce, layer, t, off
#   native_site_axis.csv    (optional) blend, occurrence, file, model, layer,
#                           t, off, parent_cos, blend_cost_bits,
#                           blend_next_entropy
#
# Figures (pdf + png, 400 dpi; same names as the Python drafts, overwriting):
#   fig_axis_position   t (top) + off-axis residual (bottom), five blends
#   fig_parent_geometry cos(parent1, parent2) by layer -- the fusion test
#   fig_summary_plane   final-layer (t, off), arrows stock -> FinneganLM
#   fig_cosine_appendix all candidate cosines, both models
#   fig_nonce_axis      blend vs matched nonce on the same parent axis
#   fig_functional_costs word cost in bits/token within each frame
#   fig_native_sites    axis curves at the blends' corpus sites (if CSV present)

library(tidyverse)

PAL    <- c("FinneganLM" = "#1F5FA8", "stock GPT-2" = "#D17A22")
LTY    <- c("FinneganLM" = "solid",   "stock GPT-2" = "42")
BLENDS <- c("woid", "twone", "laughtears", "kidscad", "cropse")
MODELS <- c("FinneganLM", "stock GPT-2")

theme_lr <- theme_minimal(base_size = 9) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major = element_line(color = "grey92", linewidth = .4),
        strip.text       = element_text(face = "italic", size = 9.5),
        legend.position  = "bottom",
        legend.title     = element_blank(),
        axis.title       = element_text(size = 9),
        plot.caption     = element_text(size = 7, color = "grey40", hjust = 0))

fct <- function(d) mutate(d, blend = factor(blend, BLENDS),
                          model = factor(model, MODELS))
setwd("/Users/gasperbegus/Downloads")

axisd <- read_csv("blend_axis_long.csv",     show_col_types = FALSE) |> fct()
cosl  <- read_csv("blend_cosine_long.csv",   show_col_types = FALSE) |> fct()
summ  <- read_csv("blend_summary.csv",       show_col_types = FALSE) |> fct()
func  <- read_csv("functional_measures.csv", show_col_types = FALSE) |> fct()
nonce <- read_csv("nonce_axis.csv",          show_col_types = FALSE) |> fct()

save_fig <- function(p, name, w, h) {
  ggsave(paste0(name, ".pdf"), p, width = w, height = h)
  ggsave(paste0(name, ".png"), p, width = w, height = h, dpi = 400)
  message("saved ", name)
}

MEAS <- c("position on parent axis (t)", "off-axis residual")

# ---------------- fig_axis_position: t (top) + off (bottom) -----------------
axis_long <- axisd |>
  pivot_longer(c(t, off), names_to = "measure", values_to = "value") |>
  mutate(measure = factor(measure, c("t", "off"), labels = MEAS))

poles <- summ |>
  distinct(blend, parent1, parent2) |>
  pivot_longer(c(parent1, parent2), names_to = "which", values_to = "parent") |>
  mutate(y = if_else(which == "parent1", -0.17, 1.10),
         measure = factor(MEAS[1], levels = MEAS))

hl_solid <- tibble(y = c(0, 1), measure = factor(MEAS[1], levels = MEAS))
hl_dot   <- tibble(y = 0.5,     measure = factor(MEAS[1], levels = MEAS))
pad      <- tibble(layer = 0, value = c(-0.24, 1.20),
                   measure = factor(MEAS[1], levels = MEAS))

p1 <- ggplot(axis_long, aes(layer, value, color = model, linetype = model)) +
  geom_hline(data = hl_solid, aes(yintercept = y),
             color = "grey55", linewidth = .3) +
  geom_hline(data = hl_dot, aes(yintercept = y),
             color = "grey55", linewidth = .3, linetype = "dotted") +
  geom_blank(data = pad, aes(layer, value), inherit.aes = FALSE) +
  geom_line(linewidth = .45) +
  geom_text(data = poles, aes(x = 0.3, y = y, label = parent),
            inherit.aes = FALSE, hjust = 0, size = 2.4,
            fontface = "italic", color = "grey30") +
  facet_grid(measure ~ blend, scales = "free_y", switch = "y") +
  scale_color_manual(values = PAL, name = NULL) +
  scale_linetype_manual(values = LTY, name = NULL) +
  scale_x_continuous(breaks = c(0, 4, 8, 12)) +
  labs(x = "layer (0 = embeddings; 12 = prediction space)", y = NULL) +
  theme_lr +
  theme(strip.placement = "outside",
        strip.text.y = element_text(face = "plain", size = 8.5))
save_fig(p1, "fig_axis_position", 8.5, 4.2)

# ---------------- fig_parent_geometry: the fusion test ----------------------
pg_labs <- summ |>
  distinct(blend, parent1, parent2) |>
  arrange(blend) |>
  mutate(lab = paste(parent1, "\u2013", parent2))

p2 <- axisd |>
  left_join(pg_labs, by = "blend") |>
  mutate(lab = factor(lab, pg_labs$lab)) |>
  ggplot(aes(layer, parent_cos, color = model, linetype = model)) +
  geom_hline(yintercept = 0, color = "grey55", linewidth = .3) +
  geom_line(linewidth = .45) +
  facet_wrap(~lab, nrow = 1) +
  scale_color_manual(values = PAL, name = NULL) +
  scale_linetype_manual(values = LTY, name = NULL) +
  scale_x_continuous(breaks = c(0, 4, 8, 12)) +
  labs(x = "layer", y = "cos(parent 1, parent 2)",
       caption = paste("above zero: parents co-located; below: opposed",
                       "(relative to the candidate set)")) +
  theme_lr
save_fig(p2, "fig_parent_geometry", 8.5, 2.4)

# ---------------- fig_summary_plane -----------------------------------------
wide <- summ |>
  select(blend, model, t12, off12) |>
  pivot_wider(names_from = model, values_from = c(t12, off12))

p3 <- ggplot(wide) +
  geom_vline(xintercept = c(0, 1), color = "grey55", linewidth = .3) +
  geom_vline(xintercept = 0.5, color = "grey55", linewidth = .3,
             linetype = "dotted") +
  geom_segment(aes(x = `t12_stock GPT-2`, y = `off12_stock GPT-2`,
                   xend = t12_FinneganLM, yend = off12_FinneganLM),
               arrow = arrow(length = unit(4, "pt"), type = "closed"),
               color = "grey45", linewidth = .35) +
  geom_point(aes(`t12_stock GPT-2`, `off12_stock GPT-2`),
             shape = 21, size = 2.3, stroke = .7,
             color = PAL["stock GPT-2"], fill = "white") +
  geom_point(aes(t12_FinneganLM, off12_FinneganLM),
             size = 2.4, color = PAL["FinneganLM"]) +
  geom_text(aes(t12_FinneganLM, off12_FinneganLM, label = blend),
            hjust = -0.12, vjust = -0.5, size = 2.7,
            fontface = "italic", color = "grey20") +
  labs(x = "final-layer position on parent axis (t)",
       y = "final-layer off-axis residual",
       caption = paste("hollow = stock GPT-2, filled = FinneganLM;",
                       "arrows show the shift; layer-11 values in",
                       "blend_summary.csv")) +
  theme_lr
save_fig(p3, "fig_summary_plane", 5.2, 4.3)

# ---------------- fig_cosine_appendix ---------------------------------------
ROLE_COL <- c(parent1 = "#1F5FA8", parent2 = "#C23B22",
              spelling = "#9A9A9A", genre = "#B8B8B8",
              unrelated = "#CFCFCF", nonce = "#555555")
ROLE_LTY <- c(parent1 = "solid", parent2 = "solid", spelling = "solid",
              genre = "solid", unrelated = "solid", nonce = "dotted")
ROLE_LAB <- c(parent1 = "first parent", parent2 = "second parent",
              spelling = "orthographic control", genre = "related control",
              unrelated = "unrelated control", nonce = "nonce probe")

p4 <- ggplot(cosl, aes(layer, cos, group = candidate,
                       color = role, linetype = role)) +
  geom_hline(yintercept = 0, color = "grey55", linewidth = .3) +
  geom_line(linewidth = .4) +
  facet_grid(model ~ blend) +
  scale_color_manual(values = ROLE_COL, labels = ROLE_LAB, name = NULL) +
  scale_linetype_manual(values = ROLE_LTY, labels = ROLE_LAB, name = NULL) +
  scale_x_continuous(breaks = c(0, 6, 12)) +
  labs(x = "layer", y = "cos(blend, candidate)") +
  guides(color = guide_legend(nrow = 1)) +
  theme_lr +
  theme(strip.text.y = element_text(face = "plain", size = 8.5))
save_fig(p4, "fig_cosine_appendix", 8.5, 4.0)

# ---------------- fig_nonce_axis: attested blend vs matched nonce -----------
comb <- bind_rows(
  axisd |> transmute(blend, model, layer, t, off, item = "attested blend"),
  nonce |> transmute(blend, model, layer, t, off, item = "matched nonce")) |>
  pivot_longer(c(t, off), names_to = "measure", values_to = "value") |>
  mutate(measure = factor(measure, c("t", "off"), labels = MEAS))

p5 <- ggplot(comb, aes(layer, value, color = model, linetype = item,
                       group = interaction(model, item))) +
  geom_hline(data = hl_solid, aes(yintercept = y),
             color = "grey55", linewidth = .3) +
  geom_hline(data = hl_dot, aes(yintercept = y),
             color = "grey55", linewidth = .3, linetype = "dotted") +
  geom_line(linewidth = .45) +
  facet_grid(measure ~ blend, scales = "free_y", switch = "y") +
  scale_color_manual(values = PAL, name = NULL) +
  scale_linetype_manual(values = c("attested blend" = "solid",
                                   "matched nonce" = "dotted"), name = NULL) +
  scale_x_continuous(breaks = c(0, 4, 8, 12)) +
  labs(x = "layer", y = NULL,
       caption = paste("nonces: woib, twome, laughteals, kidscaf, cropte --",
                       "one letter changed, absent from the Wake and from",
                       "English")) +
  theme_lr +
  theme(strip.placement = "outside",
        strip.text.y = element_text(face = "plain", size = 8.5))
save_fig(p5, "fig_nonce_axis", 8.5, 4.2)

# ---------------- fig_functional_costs --------------------------------------
ROLE_SHP <- c(blend = 17, parent1 = 16, parent2 = 16, spelling = 1,
              genre = 1, unrelated = 1, nonce_matched = 4)

func_o <- func |>
  mutate(cand_key = fct_reorder(paste(blend, candidate, sep = "__"),
                                cost_bits_per_token))

p6 <- ggplot(func_o, aes(cost_bits_per_token, cand_key,
                         color = model, shape = role)) +
  geom_point(size = 2, stroke = .7) +
  facet_wrap(~blend, scales = "free_y", nrow = 1) +
  scale_y_discrete(labels = function(x) sub("^.*__", "", x)) +
  scale_color_manual(values = PAL, name = NULL) +
  scale_shape_manual(values = ROLE_SHP, guide = "none") +
  labs(x = "word cost within the frame (bits/token; left = cheaper)",
       y = NULL,
       caption = paste("triangle = the blend, x = matched nonce,",
                       "filled = parents, hollow = controls")) +
  theme_lr +
  theme(axis.text.y = element_text(size = 7))
save_fig(p6, "fig_functional_costs", 9.5, 3.2)

# ---------------- fig_native_sites (optional) --------------------------------
if (file.exists("native_site_axis.csv")) {
  nat <- read_csv("native_site_axis.csv", show_col_types = FALSE) |> fct() |>
    mutate(a = if_else(occurrence == 1, 1, 0.45))
  nat_long <- nat |>
    pivot_longer(c(t, off), names_to = "measure", values_to = "value") |>
    mutate(measure = factor(measure, c("t", "off"), labels = MEAS))
  p7 <- ggplot(nat_long,
               aes(layer, value, color = model, linetype = model,
                   alpha = a, group = interaction(model, occurrence))) +
    geom_hline(data = hl_solid, aes(yintercept = y),
               color = "grey55", linewidth = .3) +
    geom_hline(data = hl_dot, aes(yintercept = y),
               color = "grey55", linewidth = .3, linetype = "dotted") +
    geom_line(linewidth = .45) +
    facet_grid(measure ~ blend, scales = "free_y", switch = "y") +
    scale_color_manual(values = PAL, name = NULL) +
    scale_linetype_manual(values = LTY, name = NULL) +
    scale_alpha_identity() +
    scale_x_continuous(breaks = c(0, 4, 8, 12)) +
    labs(x = "layer", y = NULL,
         caption = paste("curves at the blends' actual corpus sites, true",
                         "preceding context as frame; faint = later",
                         "occurrences (woid's second is the rainbow site)")) +
    theme_lr +
    theme(strip.placement = "outside",
          strip.text.y = element_text(face = "plain", size = 8.5))
  save_fig(p7, "fig_native_sites", 8.5, 4.2)
} else {
  message("native_site_axis.csv not found -- skipped fig_native_sites")
}