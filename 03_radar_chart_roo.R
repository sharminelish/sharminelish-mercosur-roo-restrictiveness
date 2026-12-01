# =====================================================================
# 03_radar_chart_roo.R
# Radar chart of the chapter-level rules-of-origin restrictiveness index
# (output of script 02).
#
# How to read it:
#   - shaded rings = restrictiveness bands (low / moderate / high / very high)
#   - each dot = one HS chapter, coloured by its band (darker = stricter)
#   - the most restrictive chapters (score >= 8) are named on the chart
#
# To add agreements later, bind their chapter files (columns: agreement,
# chapter, score) to `roo`; with more than one agreement the lines are
# coloured by agreement instead.
# Packages: ggplot2, readr
# =====================================================================
library(ggplot2)
library(readr)

base_dir <- Sys.getenv("ROO_DIR", unset = getwd())   # project folder (open the .Rproj)
roo <- read_csv(file.path(base_dir, "output", "roo_ri_chapter_mercosur_singapore.csv"),
                col_types = cols(chapter = "c"))
hs6 <- read_csv(file.path(base_dir, "output", "roo_ri_hs6_mercosur_singapore.csv"),
                col_types = cols(hs6 = "c", chapter = "c"))
# e.g. roo <- rbind(roo, read_csv(".../roo_ri_chapter_mercosur_egypt.csv", col_types = cols(chapter = "c")))

chapters <- sprintf("%02d", setdiff(1:97, 77))          # chapter 77 is reserved
roo <- roo[roo$chapter %in% chapters, ]
roo$pos <- match(roo$chapter, chapters)
n <- length(chapters)

# ---- Restrictiveness bands (warmer and darker = stricter) ---------------
bands <- data.frame(
  label = c("Low (1-4)", "Moderate (4-6)", "High (6-8)", "Very high (8-10)"),
  ymin  = c(0, 4, 6, 8), ymax = c(4, 6, 8, 10),
  ring  = c("#fbf7ee", "#fbf0e6", "#f9e7e4", "#f3dcdf"),   # background shading (pale)
  dot   = c("#d39e00", "#d6600e", "#b3261e", "#5e0b15")    # gold -> orange -> red -> dark red
)
bands$label <- factor(bands$label, levels = bands$label)
roo$band <- cut(roo$score, breaks = c(0, 4, 6, 8, 10.01), labels = levels(bands$label),
                right = FALSE)

# Rings drawn as one four-cornered slice per chapter, so their edges are
# straight like the index line
ring_layer <- function(b) {
  slices <- do.call(rbind, lapply(1:n, function(i) data.frame(
    id = i, x = c(i, i + 1, i + 1, i), y = c(b$ymin, b$ymin, b$ymax, b$ymax))))
  geom_polygon(data = slices, aes(x, y, group = id), fill = b$ring, colour = b$ring,
               linewidth = 0.2)
}
# White band edges and chapter spokes, drawn on top of the shading
edges  <- data.frame(x = rep(1:(n + 1), 3), y = rep(c(4, 6, 8), each = n + 1),
                     grp = rep(1:3, each = n + 1))
spokes <- data.frame(x = rep(1:n, each = 2), y = rep(c(0, 10), n), grp = rep(1:n, each = 2))

# ---- Close each line by repeating chapter 01 at the end ---------------
first <- roo[roo$pos == 1, ]; first$pos <- n + 1
roo_closed <- rbind(roo, first)
roo_closed <- roo_closed[order(roo_closed$agreement, roo_closed$pos), ]

# ---- Names for the most restrictive chapters ---------------------------
short_names <- c(
  "47" = "Pulp", "48" = "Paper", "50" = "Silk", "51" = "Wool", "52" = "Cotton",
  "54" = "Man-made filaments", "55" = "Man-made staple fibres", "56" = "Wadding, cordage",
  "58" = "Special fabrics", "59" = "Coated fabrics", "60" = "Knitted fabrics",
  "61" = "Knitted apparel", "62" = "Woven apparel", "63" = "Made-up textiles",
  "72" = "Iron & steel", "73" = "Iron & steel articles")
top <- roo[roo$score >= 8, ]
# Dots are marked with the chapter number; the names go in a note below the title
top <- top[order(-top$score, top$chapter), ]
top_items <- paste0(top$chapter, " ",
                    ifelse(top$chapter %in% names(short_names), short_names[top$chapter], ""),
                    " (", formatC(top$score, format = "f", digits = 1), ")")
# three names per line so the note never runs off the page
top_lines <- split(top_items, ceiling(seq_along(top_items) / 3))
top_note <- paste0("Most restrictive: ",
                   paste(vapply(top_lines, paste, character(1), collapse = "; "),
                         collapse = ";\n"))

coord_radar <- function(theta = "x", start = 0, direction = 1) {
  theta <- match.arg(theta, c("x", "y"))
  ggproto("CoordRadar", CoordPolar,
          theta = theta, r = ifelse(theta == "x", "y", "x"),
          start = start, direction = sign(direction),
          is_linear = function(coord) TRUE)
}

one_agreement <- length(unique(roo$agreement)) == 1
avg <- round(mean(hs6$score, na.rm = TRUE), 2)

p <- ggplot() +
  # shaded bands
  lapply(seq_len(nrow(bands)), function(i) ring_layer(bands[i, ])) +
  # band edges and spokes
  geom_path(data = edges, aes(x, y, group = grp), colour = "#ffffff", linewidth = 0.8) +
  geom_path(data = spokes, aes(x, y, group = grp), colour = "#ffffff", linewidth = 0.3) +
  # the index line
  geom_path(data = roo_closed,
            aes(pos, score, group = agreement,
                colour = if (one_agreement) NULL else agreement),
            colour = if (one_agreement) "#191919" else NULL,
            linewidth = 0.7) +
  # scale numbers along the chapter-01 spoke
  annotate("label", x = 1, y = c(4, 6, 8, 10), label = c(4, 6, 8, 10),
           size = 2.8, colour = "#666666", fill = "#ffffff", label.size = 0,
           label.padding = unit(0.08, "lines")) +
  scale_x_continuous(breaks = 1:n, labels = chapters, limits = c(1, n + 1),
                     expand = c(0, 0)) +
  scale_y_continuous(limits = c(0, 10.3), breaks = NULL) +
  coord_radar() +
  labs(title = "How strict are MERCOSUR-Singapore rules of origin?",
       subtitle = paste0("Restrictiveness index by HS chapter, 1 (least) to 10 (most). ",
                         "Average across all HS6 lines: ", avg, "\n", top_note),
       caption = paste("Method: Ayele, Gasiorek & Tong Koecklin (2023), World Trade Review;",
                       "chapter score = simple average of HS6 lines.",
                       "Source: Annex 3-B, MERCOSUR-Singapore FTA."),
       fill = "Restrictiveness", colour = NULL) +
  theme_void(base_size = 11) +
  theme(legend.position = "bottom",
        legend.title = element_text(size = 10, colour = "#191919"),
        legend.text = element_text(size = 9, colour = "#191919"),
        axis.text.x = element_text(size = 7, colour = "#666666"),
        plot.title = element_text(size = 15, face = "bold", colour = "#191919",
                                  margin = margin(b = 4)),
        plot.subtitle = element_text(size = 10, colour = "#666666", margin = margin(b = 8)),
        plot.caption = element_text(size = 8, colour = "#666666", hjust = 0),
        plot.margin = margin(15, 15, 15, 15))

if (one_agreement) {
  p <- p +
    # one dot per chapter, coloured by its band; white ring keeps dots apart
    geom_point(data = roo, aes(pos, score, fill = band), shape = 21, size = 2.6,
               colour = "#ffffff", stroke = 0.6) +
    scale_fill_manual(values = setNames(bands$dot, bands$label), drop = FALSE) +
    guides(fill = guide_legend(override.aes = list(size = 4))) +
    # names of the most restrictive chapters
    geom_label(data = top, aes(pos, pmax(score - 0.9, 0), label = chapter),
               size = 2.8, fontface = "bold", colour = "#191919", fill = "#ffffff",
               label.size = 0, label.padding = unit(0.1, "lines"))
} else {
  p <- p + scale_colour_manual(values = c("MERCOSUR-Singapore" = "#1b64be",
                                          "MERCOSUR-Egypt"     = "#f47230",
                                          "EU-MERCOSUR"        = "#191919"))
}

out <- file.path(base_dir, "output", "roo_ri_radar.png")
ggsave(out, p, width = 9, height = 10, dpi = 200, bg = "white")
cat("Saved:", out, "\n")
