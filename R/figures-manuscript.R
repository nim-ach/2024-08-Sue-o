## Figures for the manuscript (English labels).
## Run from the project root: Rscript R/figures-manuscript.R
## Writes figures/fig1-paired-duration.png and
## figures/fig2-sleep-window.png, plus TIFF copies in manuscript/submission/.
## Same data and design as the
## figures in docs/index.qmd (fig-pareada and fig-ventana).

library(data.table)
library(ggplot2)

load("data/sleep.RData")
d <- as.data.table(sleep)

## Same look as writR::theme_writr(), written here so the script only needs ggplot2
theme_ms <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(plot.background = element_rect(fill = "white", colour = NA),
          panel.grid.minor = element_blank(),
          panel.grid.major.x = element_blank(),
          strip.text = element_text(face = "bold", hjust = 0),
          legend.position = "bottom")
}
day_cols <- c("School days" = "#3B6FB6", "Weekends" = "#E07B39")
clock <- function(h) {
  m <- round((h %% 24) * 60)
  sprintf("%02d:%02d", (m %/% 60) %% 24, m %% 60)
}
f1 <- function(x) formatC(x, format = "f", digits = 1)

## Participants with valid sleep on both day types
paired <- d[!is.na(munich_horas_finde) & !is.na(munich_horas_semana)]
n_par <- nrow(paired)

## Chronotype in three groups (rMEQ categories)
paired[, chronotype := factor(fcase(grepl("vespertino", ho_cat), "Evening",
                                    ho_cat == "Intermedio", "Intermediate",
                                    grepl("matutino", ho_cat), "Morning"),
                              levels = c("Morning", "Intermediate", "Evening"))]

## Figure 1. Paired sleep duration -------------------------------------------
dur <- data.table(id = rep(paired$id, 2),
                  day = factor(rep(c("School days", "Weekends"), each = n_par),
                               levels = c("School days", "Weekends")),
                  hours = c(paired$munich_horas_semana, paired$munich_horas_finde))
set.seed(1)
dur[, x := as.numeric(day) + rep(runif(n_par, -0.08, 0.08), 2)]
med <- dur[, .(hours = median(hours)), by = day]

fig1 <- ggplot(dur, aes(x, hours)) +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = 8, ymax = 10, fill = "grey85", alpha = 0.6) +
  geom_line(aes(group = id), colour = "grey55", alpha = 0.35, linewidth = 0.35) +
  geom_point(aes(colour = day), size = 1.4, alpha = 0.7) +
  geom_point(data = med, aes(as.numeric(day), hours), shape = 23, size = 4, fill = "white",
             colour = "black", stroke = 0.8) +
  scale_colour_manual(values = day_cols, guide = "none") +
  scale_x_continuous(breaks = 1:2, labels = levels(dur$day), expand = expansion(add = 0.4)) +
  scale_y_continuous(breaks = seq(0, 16, 2)) +
  labs(x = NULL, y = "Reported sleep duration (h)") +
  theme_ms() +
  theme(axis.text = element_text(size = 11), axis.title = element_text(size = 12))

## Figure 2. Sleep window by chronotype and day type --------------------------
window <- paired[!is.na(chronotype), .(
  day = c("School days", "Weekends"),
  start = c(median(munich_dormir_semana), median(munich_dormir_finde)),
  end = c(median(munich_despertar_semana), median(munich_despertar_finde)),
  hours = c(median(munich_horas_semana), median(munich_horas_finde)),
  n = .N), by = chronotype]
setorder(window, chronotype)
window[, group := factor(sprintf("%s (n = %d)", chronotype, n),
                         levels = rev(unique(sprintf("%s (n = %d)", chronotype, n))))]
window[, day := factor(day, levels = c("Weekends", "School days"))]

fig2 <- ggplot(window, aes(y = day, colour = day)) +
  geom_segment(aes(x = start, xend = end, yend = day), linewidth = 7, lineend = "butt") +
  geom_text(aes(x = (start + end) / 2, label = paste(f1(hours), "h")), colour = "white",
            size = 3.6, fontface = "bold") +
  facet_wrap(~ group, ncol = 1, strip.position = "left") +
  scale_colour_manual(values = day_cols, guide = "none") +
  scale_x_continuous(breaks = seq(-2, 12, 2), labels = clock, limits = c(-2.5, 12)) +
  labs(x = "Clock time", y = NULL) +
  theme_ms() +
  theme(strip.placement = "outside", strip.text.y.left = element_text(angle = 0, hjust = 1, size = 10),
        axis.text = element_text(size = 10), panel.spacing = unit(0.4, "lines"))

dir.create("manuscript/figures", showWarnings = FALSE)
ggsave("figures/fig1-paired-duration.png", fig1, width = 5.5, height = 4.8, dpi = 300, bg = "white")
ggsave("figures/fig2-sleep-window.png", fig2, width = 7, height = 3.8, dpi = 300, bg = "white")

## Values quoted in the text, for checking against the manuscript
print(med)
print(window[, .(group, day, start = clock(start), end = clock(end), hours, n)])

## TIFF copies for journal submission (manuscript/submission/)
dir.create("manuscript/submission", showWarnings = FALSE)
ggsave("manuscript/submission/Figure1.tiff", fig1, width = 5.5, height = 4.8, dpi = 300, bg = "white", device = "tiff", compression = "lzw")
ggsave("manuscript/submission/Figure2.tiff", fig2, width = 7, height = 3.8, dpi = 300, bg = "white", device = "tiff", compression = "lzw")
