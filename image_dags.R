# Create diagrams of example eprocess DAG structures.


# Setup =======================================================================

suppressPackageStartupMessages({
  library(grDevices)
  library(grid)
})

# Create output directory if it does not already exist.
out_dir <- "images"
if (!dir.exists(out_dir)) {
  dir.create(out_dir, recursive = TRUE)
}


# Palette =====================================================================

PAL <- list(
  card_bg      = "#FFFFFF",
  card_border  = "#CBD5E1",
  navy_primary = "#1B365D",
  navy_dark    = "#102340",
  teal_accent  = "#0F766E",
  teal_light   = "#F0FDFA",
  teal_mint    = "#CCFBF1",
  coral_warn   = "#D95F02",
  coral_light  = "#FFF7ED",
  slate_text   = "#0F172A",
  slate_muted  = "#475569",
  edge_grey    = "#64748B",
  edge_light   = "#94A3B8"
)

# FPTP example ================================================================

generate_fptp <- function(filepath) {
  svg(filepath, width = 5.2, height = 4.5, bg = PAL$card_bg)
  on.exit(dev.off(), add = TRUE)

  grid.newpage()
  pushViewport(viewport(width = 0.98, height = 0.97))

  # Outer card frame (matches original 0.445 * 11.6 in panel proportions)
  grid.roundrect(
    x = 0.50, y = 0.50, width = 0.975, height = 0.96,
    r = unit(10, "pt"),
    gp = gpar(fill = PAL$card_bg, col = PAL$card_border, lwd = 1.8)
  )

  # Header & pedagogical subtitle
  grid.text(
    "4-candidate FPTP (union null)",
    x = 0.50, y = 0.915,
    gp = gpar(col = PAL$navy_primary, fontface = "bold", fontsize = 13.5)
  )
  grid.text(
    "Must refute ALL 3 pairwise nulls to confirm C1",
    x = 0.50, y = 0.85,
    gp = gpar(col = PAL$slate_muted, fontface = "bold", fontsize = 11.2)
  )

  # Coordinates for root and 3 leaf nodes
  root_x <- 0.50
  root_y <- 0.695
  root_w <- 0.68
  root_h <- 0.18

  leaf_x <- c(0.19, 0.50, 0.81)
  leaf_y <- 0.24
  leaf_w <- 0.275
  leaf_h <- 0.245

  # Connecting edges (Root -> LeafNodes)
  for (lx in leaf_x) {
    grid.lines(
      x = c(root_x, lx),
      y = c(root_y - root_h / 2, leaf_y + leaf_h / 2),
      arrow = arrow(length = unit(6.5, "pt"), type = "closed", ends = "first"),
      gp = gpar(col = PAL$edge_grey, fill = PAL$edge_grey, lwd = 2.2)
    )
  }

  # Top Root CompositeNode
  grid.roundrect(
    x = root_x, y = root_y, width = root_w, height = root_h,
    r = unit(8, "pt"),
    gp = gpar(fill = PAL$navy_primary, col = PAL$navy_primary)
  )
  grid.text(
    'Root node',
    x = root_x, y = root_y + 0.036,
    gp = gpar(col = "#FFFFFF", fontsize = 13)
  )
  grid.text(
    "Combiner: min-of-running-max",
    x = root_x, y = root_y - 0.038,
    gp = gpar(col = PAL$teal_mint, fontface = "bold", fontsize = 12.5)
  )

  # Bottom LeafNodes (C1 > C2, C1 > C3, C1 > C4)
  leaf_labels <- c("C1 > C2", "C1 > C3", "C1 > C4")

  for (i in seq_along(leaf_x)) {
    grid.roundrect(
      x = leaf_x[i], y = leaf_y, width = leaf_w, height = leaf_h,
      r = unit(7, "pt"),
      gp = gpar(fill = PAL$teal_light, col = PAL$teal_accent, lwd = 1.8)
    )
    grid.text(
      "Leaf node",
      x = leaf_x[i], y = leaf_y + 0.056,
      gp = gpar(col = PAL$slate_text, fontsize = 13)
    )
    grid.text(
      leaf_labels[i],
      x = leaf_x[i], y = leaf_y - 0.036,
      gp = gpar(col = PAL$teal_accent, fontface = "bold", fontsize = 12.5)
    )
  }

  popViewport()
}

# AWAIRe example ==============================================================

generate_awaire <- function(filepath) {
  svg(filepath, width = 6.0, height = 4.5, bg = PAL$card_bg)
  on.exit(dev.off(), add = TRUE)

  grid.newpage()
  pushViewport(viewport(width = 0.985, height = 0.97))

  # Outer card frame (matches original 0.515 * 11.6 in panel proportions)
  grid.roundrect(
    x = 0.50, y = 0.50, width = 0.98, height = 0.96,
    r = unit(10, "pt"),
    gp = gpar(fill = PAL$card_bg, col = PAL$card_border, lwd = 1.8)
  )

  # Header & pedagogical subtitle
  grid.text(
    "IRV (union-intersection null)",
    x = 0.50, y = 0.915,
    gp = gpar(col = PAL$teal_accent, fontface = "bold", fontsize = 13.5)
  )
  grid.text(
    "AWAIRE: refute >= 1 requirement per alt-order, across ALL alt-orders",
    x = 0.50, y = 0.85,
    gp = gpar(col = PAL$slate_muted, fontface = "bold", fontsize = 11.2)
  )

  # Layer coordinates
  root_x <- 0.50
  root_y <- 0.715
  root_w <- 0.62
  root_h <- 0.16

  alt_x  <- c(0.24, 0.76)
  alt_y  <- 0.455
  alt_w  <- 0.37
  alt_h  <- 0.16

  db_x   <- c(0.19, 0.50, 0.81)
  db_y   <- 0.185
  db_w   <- 0.255
  db_h   <- 0.175
  
  db_x2 <- (db_x[1:2] + db_x[2:3]) / 2

  # Edges: Alt-Order CompositeNodes -> Root CompositeNode
  for (ax in alt_x) {
    grid.lines(
      x = c(root_x, ax),
      y = c(root_y - root_h / 2, alt_y + alt_h / 2),
      arrow = arrow(length = unit(6, "pt"), type = "closed", ends = "first"),
      gp = gpar(col = PAL$edge_grey, fill = PAL$edge_grey, lwd = 2)
    )
  }

  # Edges: Shared DB LeafNodes -> Alt-Order CompositeNodes (illustrating DAG reuse)
  dag_edges <- list(
    c(alt_x[1] - 0.04, db_x[1]),
    c(alt_x[1] + 0.04, db_x[2]),
    c(alt_x[2] - 0.04, db_x[2]),
    c(alt_x[2] + 0.04, db_x[3])
  )
  for (e in dag_edges) {
    grid.lines(
      x = c(e[1], e[2]),
      y = c(alt_y - alt_h / 2, db_y + db_h / 2),
      gp = gpar(col = PAL$edge_light, lwd = 1.8)
    )
  }

  # Top Root CompositeNode
  grid.roundrect(
    x = root_x, y = root_y, width = root_w, height = root_h,
    r = unit(8, "pt"),
    gp = gpar(fill = PAL$navy_primary, col = PAL$navy_primary)
  )
  grid.text(
    "Union over alt-orders",
    x = root_x, y = root_y + 0.033,
    gp = gpar(col = "#FFFFFF", fontface = "bold", fontsize = 11.8)
  )
  grid.text(
    "Combiner: min-of-running-max",
    x = root_x, y = root_y - 0.035,
    gp = gpar(col = PAL$teal_mint, fontsize = 10.5)
  )

  # Middle Layer: Alt-Order CompositeNodes
  alt_labels <- c("Alt-order 1", "Alt-order m")
  for (i in seq_along(alt_x)) {
    grid.roundrect(
      x = alt_x[i], y = alt_y, width = alt_w, height = alt_h,
      r = unit(7, "pt"),
      gp = gpar(fill = PAL$teal_accent, col = PAL$teal_accent)
    )
    grid.text(
      alt_labels[i],
      x = alt_x[i], y = alt_y + 0.033,
      gp = gpar(col = "#FFFFFF", fontface = "bold", fontsize = 11.4)
    )
    grid.text(
      "Combiner: Largest",
      x = alt_x[i], y = alt_y - 0.035,
      gp = gpar(col = PAL$teal_mint, fontsize = 10.2)
    )
  }

  # Ellipsis between Alt-Order 1 and Alt-Order m
  grid.text(
    "...",
    x = 0.50, y = alt_y + 0.005,
    gp = gpar(col = PAL$slate_muted, fontface = "bold", fontsize = 18)
  )

  # Bottom Layer: Shared Pool of Directly-Beats (DB) LeafNodes
  db_titles <- c(expression(Req[1]), expression(Req[j]), expression(Req[k]))
  db_subs   <- c("", "(shared requirement)", "")

  for (i in seq_along(db_x)) {
    grid.roundrect(
      x = db_x[i], y = db_y, width = db_w, height = db_h,
      r = unit(6, "pt"),
      gp = gpar(fill = PAL$coral_light, col = PAL$coral_warn, lwd = 1.6)
    )
    grid.text(
      db_titles[i],
      x = db_x[i], y = db_y + 0.032,
      gp = gpar(col = "#9A3412", fontsize = 16)
    )
    grid.text(
      db_subs[i],
      x = db_x[i], y = db_y - 0.036,
      gp = gpar(col = "#7C2D12", fontsize = 10)
    )
    grid.text(
      "...",
      x = db_x2, y = db_y,
      gp = gpar(col = PAL$coral_warn, fontface = "bold", fontsize = 18)
    )
  }

  popViewport()
}


# Make the diagrams ===========================================================

generate_fptp(  file.path(out_dir, "example_fptp.svg"))
generate_awaire(file.path(out_dir, "example_awaire.svg"))
