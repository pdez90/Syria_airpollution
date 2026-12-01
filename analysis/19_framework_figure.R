# ============================================================
# 19_framework_figure.R — Figure 1: conceptual framework (redrawn
# without the post-war transition boxes; adds the case studies that
# test each expected outcome). Needs only ggplot2.
# Output: <fig_dir>/Figure1_conceptual_framework.png/.pdf
# ============================================================
if (!exists("fig_dir")) source("00_config_v2.R")
suppressPackageStartupMessages(library(ggplot2))

box <- function(xmin, xmax, ymin, ymax, fill, col = "grey45", lty = "solid", lw = 0.5)
  annotate("rect", xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill, colour = col, linetype = lty, linewidth = lw)
txt <- function(x, y, label, size = 3.6, face = "plain", col = "black", ...)
  annotate("text", x = x, y = y, label = label, size = size, fontface = face, colour = col, lineheight = 0.95, ...)
arr <- function(x, y0, y1) annotate("segment", x = x, xend = x, y = y0, yend = y1, linewidth = 0.6,
                                     arrow = arrow(length = unit(0.18, "cm"), type = "closed"), colour = "grey20")

outx <- c(1.6, 4.2, 6.8, 9.4)
outcomes <- c("Acute pollution\nspikes", "Long-term\npollution increases", "Long-term\npollution declines", "Spatial redistribution\nof pollution")
examples <- c("bombardment, incendiary fires,\nrefinery strikes, sudden\nchanges in traffic",
              "informal oil production,\ngenerator use,\ndisplacement influx",
              "sieges, industrial shutdown,\ndepopulation,\neconomic collapse",
              "population movement,\nshifting territorial\ncontrol")
cases <- c("Tested in C1, C2, C3", "Tested in C5, C6, C9", "Tested in C4, C7, C8,\nC10, C11, C12", "Tested in the phase\nmaps (Figure 3)")

p <- ggplot() +
  box(3.2, 7.8, 9.0, 10.0, "#E8A19B") + txt(5.5, 9.5, "Armed conflict", 4.6, "bold") +
  arr(5.5, 9.0, 8.25) +
  box(0.6, 10.4, 6.75, 8.2, "#F6D088", col = "#B8860B", lw = 0.7) +
  txt(5.5, 7.75, "CONFLICT DYNAMICS - AIR POLLUTION PATHWAYS", 4.0, "bold") +
  txt(5.5, 7.13, "fires  |  transportation disruption  |  oil & energy infrastructure  |\nessential service disruption  |  industrial activity  |  displacement", 3.4, "bold", "grey25") +
  arr(5.5, 6.75, 6.0) +
  box(0.3, 10.7, 4.95, 5.95, "#F2B880") + txt(5.5, 5.45, "AIR POLLUTION CHANGE / AIR QUALITY OUTCOMES", 4.2, "bold")
for (i in 1:4) {
  p <- p + box(outx[i] - 1.25, outx[i] + 1.25, 3.6, 4.85, "#FAEBD0") +
    txt(outx[i], 4.22, outcomes[i], 3.4, "bold") +
    txt(outx[i], 3.1, examples[i], 2.9, "italic", "grey30") +
    txt(outx[i], 2.35, cases[i], 2.9, "plain", "#8B1A1A")
}
p <- p +
  annotate("segment", x = 10.95, xend = 10.95, y = 4.2, yend = 7.47, linetype = "dashed", colour = "grey45", linewidth = 0.45) +
  annotate("segment", x = 10.95, xend = 10.45, y = 7.47, yend = 7.47, linetype = "dashed", colour = "grey45", linewidth = 0.45,
           arrow = arrow(length = unit(0.15, "cm"), type = "closed")) +
  annotate("segment", x = 10.7, xend = 10.95, y = 4.2, yend = 4.2, linetype = "dashed", colour = "grey45", linewidth = 0.45) +
  txt(11.25, 5.85, "environmental grievances, resource competition and\nhealth burdens can feed back into conflict dynamics",
      2.6, "italic", "grey40", angle = 90) +
  coord_cartesian(xlim = c(0.2, 11.6), ylim = c(1.95, 10.1), expand = FALSE) +
  theme_void() + theme(plot.background = element_rect(fill = "white", colour = NA))

ggsave(file.path(fig_dir, "Figure1_conceptual_framework.png"), p, width = 8.5, height = 6.4, dpi = 300, bg = "white")
ggsave(file.path(fig_dir, "Figure1_conceptual_framework.pdf"), p, width = 8.5, height = 6.4, bg = "white")
message("Figure 1 written to ", fig_dir)
