# Create diagram of the reusable SHANGRLA architecture.
# Highlight `NonnegMean` and `eprocess`.


# Setup =======================================================================

suppressPackageStartupMessages({
  library(grDevices)
  library(graphics)
  library(grid)
  library(stats)
})

# Create output directory if it does not already exist.
out_dir <- "images"
if (!dir.exists(out_dir)) {
  dir.create(out_dir, recursive = TRUE)
}


# Palette =====================================================================

PAL <- list(
  poster_bg     = "#F1F5F9",
  card_bg       = "#FFFFFF",
  card_border   = "#CBD5E1",
  navy_primary  = "#1B365D",
  navy_dark     = "#102340",
  teal_accent   = "#0F766E",
  teal_light    = "#F0FDFA",
  teal_mint     = "#CCFBF1",
  coral_warn    = "#D95F02",
  coral_light   = "#FFF7ED",
  coral_pill    = "#FFEDD5",
  amber_gold    = "#D97706",
  crimson_alert = "#BE123C",
  emerald_win   = "#059669",
  slate_text    = "#0F172A",
  slate_muted   = "#475569",
  sky_light     = "#BAE6FD",
  sky_strong    = "#0284C7"
)


# Diagram =====================================================================

generate_diagram <- function(filepath) {
  svg(filepath, width = 11.6, height = 4.4, bg = PAL$card_bg)
  diagram()
  on.exit(dev.off(), add = TRUE)
}

diagram <- function() {
  grid.newpage()
  pushViewport(viewport(width = 0.99, height = 0.97))
  
  # Outer Left Container: Domain Layer
  grid.roundrect(
    x = 0.148, y = 0.50, width = 0.285, height = 0.94,
    r = unit(10, "pt"),
    gp = gpar(fill = PAL$coral_light, col = PAL$coral_warn, lwd = 2, lty = "dashed")
  )
  grid.text(
    "DOMAIN LAYER (swappable)",
    x = 0.148, y = 0.915,
    gp = gpar(col = "#9A3412", fontface = "bold", fontsize = 13.5)
  )
  
  # Domain Input Cards
  domain_cards <- c(
    "Election ballots",
    "Online A/B event logs",
    "Clinical / QC streams"
  )
  card_y <- c(0.73, 0.54, 0.35)
  for (i in seq_along(domain_cards)) {
    grid.roundrect(
      x = 0.148, y = card_y[i], width = 0.245, height = 0.145,
      r = unit(7, "pt"),
      gp = gpar(fill = "#FFFFFF", col = PAL$coral_warn, lwd = 1.6)
    )
    grid.text(
      domain_cards[i],
      x = 0.148, y = card_y[i],
      gp = gpar(col = PAL$slate_text, fontface = "bold", fontsize = 12.5)
    )
  }
  
  # Assorter Pill
  grid.roundrect(
    x = 0.148, y = 0.145, width = 0.235, height = 0.135,
    r = unit(6, "pt"),
    gp = gpar(fill = PAL$coral_pill, col = NA)
  )
  grid.text(
    expression("Data: " * X[i] %in% group("[", list(0, u), "]")),
    x = 0.148, y = 0.145,
    gp = gpar(col = "#9A3412", fontface = "bold", fontsize = 14)
  )
  
  # Outer Right Container: Generic Sequential Engine
  grid.roundrect(
    x = 0.668, y = 0.50, width = 0.655, height = 0.94,
    r = unit(10, "pt"),
    gp = gpar(fill = PAL$teal_light, col = PAL$teal_accent, lwd = 2)
  )
  grid.text(
    "GENERIC SEQUENTIAL ENGINE (election-agnostic)",
    x = 0.668, y = 0.915,
    gp = gpar(col = PAL$teal_accent, fontface = "bold", fontsize = 13.5)
  )
  
  # Arrow 1 -> 2
  grid.lines(
    x = c(0.292, 0.365), y = c(0.48, 0.48),
    arrow = arrow(length = unit(8, "pt"), type = "closed"),
    gp = gpar(col = PAL$navy_primary, fill = PAL$navy_primary, lwd = 2.8)
  )
  grid.text(
    expression(X[t]),
    x = 0.318, y = 0.535,
    gp = gpar(col = PAL$navy_primary, fontface = "bold", fontsize = 14)
  )
  
  # Tier 2 Box: NonnegMean(u, N, t)
  grid.roundrect(
    x = 0.512, y = 0.47, width = 0.285, height = 0.76,
    r = unit(9, "pt"),
    gp = gpar(fill = "#FFFFFF", col = PAL$navy_primary, lwd = 2)
  )
  grid.roundrect(
    x = 0.512, y = 0.785, width = 0.285, height = 0.13,
    r = unit(8, "pt"),
    gp = gpar(fill = PAL$navy_primary, col = PAL$navy_primary)
  )
  grid.text(
    "NonnegMean",
    x = 0.512, y = 0.785,
    gp = gpar(col = "#FFFFFF", fontfamily = "mono", fontface = "bold", fontsize = 13)
  )
  
  grid.text(
    "Tests:",
    x = 0.386, y = 0.655, just = "left",
    gp = gpar(col = PAL$teal_accent, fontface = "bold", fontsize = 12)
  )
  grid.text(
    expression((H[0]: mu <= mu[0])),
    x = 0.436, y = 0.655, just = "left",
    gp = gpar(col = PAL$teal_accent, fontface = "bold", fontsize = 12)
  )
  grid.text(
    "• Betting test supermartingale \n• ALPHA test supermartingale\n• Wald's SPRT\n• etc.",
    x = 0.386, y = 0.515, just = "left",
    gp = gpar(col = PAL$slate_text, fontsize = 11.2, lineheight = 1.28)
  )
  grid.text(
    "Adaptive estimators / bets:",
    x = 0.386, y = 0.335, just = "left",
    gp = gpar(col = PAL$teal_accent, fontface = "bold", fontsize = 12)
  )
  grid.text(
    "• Truncated shrinkage\n• aGRAPA\n• etc.",
    x = 0.386, y = 0.235, just = "left",
    gp = gpar(col = PAL$slate_text, fontsize = 11.2)
  )
  
  # Arrow 2 -> 3
  grid.lines(
    x = c(0.656, 0.712), y = c(0.48, 0.48),
    arrow = arrow(length = unit(8, "pt"), type = "closed"),
    gp = gpar(col = PAL$teal_accent, fill = PAL$teal_accent, lwd = 2.8)
  )
  grid.text(
    expression(E[t]),
    x = 0.684, y = 0.535,
    gp = gpar(col = PAL$teal_accent, fontface = "bold", fontsize = 14)
  )
  
  # Tier 3 Box: eprocess DAG
  grid.roundrect(
    x = 0.848, y = 0.47, width = 0.265, height = 0.76,
    r = unit(9, "pt"),
    gp = gpar(fill = "#FFFFFF", col = PAL$teal_accent, lwd = 2)
  )
  grid.roundrect(
    x = 0.848, y = 0.785, width = 0.265, height = 0.13,
    r = unit(8, "pt"),
    gp = gpar(fill = PAL$teal_accent, col = PAL$teal_accent)
  )
  grid.text(
    "eprocess",
    x = 0.848, y = 0.785,
    gp = gpar(col = "#FFFFFF", fontfamily = "mono", fontface = "bold", fontsize = 13)
  )
  
  grid.text(
    "Node registry:",
    x = 0.732, y = 0.655, just = "left",
    gp = gpar(col = PAL$navy_primary, fontface = "bold", fontsize = 12)
  )
  grid.text(
    "• Leaf nodes\n• Composite nodes\n   (with combining functions)",
    x = 0.732, y = 0.545, just = "left",
    gp = gpar(col = PAL$slate_text, fontsize = 11, lineheight = 1.25)
  )
  grid.text(
    "Root node:",
    x = 0.732, y = 0.395, just = "left",
    gp = gpar(col = PAL$navy_primary, fontface = "bold", fontsize = 12)
  )
  grid.text(
    "• Contains e-process for\n  desired composite hypothesis",
    x = 0.732, y = 0.315, just = "left",
    gp = gpar(col = PAL$slate_text, fontsize = 11, lineheight = 1.25)
  )
  
  # Stopping Output Pill
  grid.roundrect(
    x = 0.848, y = 0.185, width = 0.23, height = 0.125,
    r = unit(6, "pt"),
    gp = gpar(fill = PAL$teal_mint, col = NA)
  )
  grid.text(
    expression("Decision: " * max(bgroup("(", E[t]^("root"), ")")) >= frac(1, alpha)),
    x = 0.848, y = 0.185,
    gp = gpar(col = PAL$teal_accent, fontface = "bold", fontsize = 14)
  )
  
  popViewport()
}


# Make the diagram ============================================================

generate_diagram(file.path(out_dir, "architecture.svg"))
