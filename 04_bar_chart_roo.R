# =====================================================================
# 04_bar_chart_roo.R
# Easy-to-read charts of the rules-of-origin restrictiveness index
# (output of script 02):
#   1. roo_ri_by_section.png  - one bar per HS section (21 sectors), sorted
#   2. roo_ri_by_chapter.png  - every HS chapter, grouped by sector
# Bars are coloured by restrictiveness band, and every bar shows its value.
# Packages: ggplot2, readr
# =====================================================================
library(ggplot2)
library(readr)

base_dir <- Sys.getenv("ROO_DIR", unset = getwd())   # project folder (open the .Rproj)
hs6 <- read_csv(file.path(base_dir, "output", "roo_ri_hs6_mercosur_singapore.csv"),
                col_types = cols(hs6 = "c", chapter = "c"))
hs6 <- hs6[!is.na(hs6$score), ]
hs6$ch <- as.integer(hs6$chapter)

# ---- HS sections (HS 2017) -------------------------------------------
sections <- data.frame(
  from = c(1, 6, 15, 16, 25, 28, 39, 41, 44, 47, 50, 64, 68, 71, 72, 84, 86, 90, 93, 94, 97),
  to   = c(5, 14, 15, 24, 27, 38, 40, 43, 46, 49, 63, 67, 70, 71, 83, 85, 89, 92, 93, 96, 97),
  name = c("Animals & animal products", "Vegetable products", "Fats & oils",
           "Food, drinks & tobacco", "Minerals & fuels", "Chemicals",
           "Plastics & rubber", "Leather & furs", "Wood & cork", "Pulp & paper",
           "Textiles & clothing", "Footwear & headgear", "Stone, ceramics & glass",
           "Precious stones & metals", "Base metals (iron, steel, etc.)",
           "Machinery & electrical", "Vehicles, aircraft & ships",
           "Instruments & clocks", "Arms", "Furniture, toys & misc.", "Works of art"))
hs6$section <- sections$name[findInterval(hs6$ch, sections$from)]

# ---- Bands: gold -> orange -> red -> dark red (warmer and darker = stricter)
# Each step is also darker than the one before, so the order still reads
# in greyscale print and for colour-blind readers.
band_levels <- c("Low (1-4)", "Moderate (4-6)", "High (6-8)", "Very high (8-10)")
band_cols   <- c("#d39e00", "#d6600e", "#b3261e", "#5e0b15")
# bands use the score as shown (one decimal), so a bar labelled 6.0 is "High"
band_of <- function(x) factor(cut(round(x, 1), c(0, 4, 6, 8, 10.01), labels = band_levels, right = FALSE),
                              levels = band_levels)

ink <- "#191919"; ink2 <- "#666666"
avg <- mean(hs6$score)
base_theme <- theme_minimal(base_size = 11) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line(colour = "#e6e6e6", linewidth = 0.4),
        axis.text = element_text(colour = ink), axis.title.x = element_text(colour = ink2, size = 9),
        plot.title = element_text(face = "bold", size = 14, colour = ink),
        plot.subtitle = element_text(colour = ink2, size = 10, margin = margin(b = 10)),
        plot.caption = element_text(colour = ink2, size = 8, hjust = 0),
        plot.title.position = "plot", plot.caption.position = "plot",
        legend.position = "top", legend.justification = "left",
        legend.title = element_text(size = 9, colour = ink2),
        legend.text = element_text(size = 9, colour = ink))
caption <- paste("Index 1 (least restrictive) to 10 (most). Method: Ayele, Gasiorek & Tong Koecklin (2023),",
                 "World Trade Review.\nScores are simple averages of HS6 product lines.",
                 "Source: Annex 3-B, MERCOSUR-Singapore FTA.")

# ---- 1. By HS section ---------------------------------------------------
sec <- aggregate(score ~ section, data = hs6, FUN = mean)
sec$n <- as.vector(table(hs6$section)[sec$section])
sec$band <- band_of(sec$score)
sec$section <- factor(sec$section, levels = sec$section[order(sec$score)])

p1 <- ggplot(sec, aes(score, section, fill = band)) +
  geom_col(width = 0.72) +
  geom_text(aes(label = formatC(score, format = "f", digits = 1)),
            hjust = -0.25, size = 3.2, colour = ink) +
  scale_fill_manual(values = setNames(band_cols, band_levels), drop = FALSE,
                    name = "Restrictiveness") +
  scale_x_continuous(limits = c(0, 10.6), breaks = 0:10, expand = c(0, 0)) +
  labs(title = "Which sectors face the strictest rules of origin?",
       subtitle = paste0("MERCOSUR-Singapore FTA: rules-of-origin restrictiveness by HS section. ",
                         "Average across all products: ", formatC(avg, format = "f", digits = 2)),
       x = "Restrictiveness index (1 = easy to qualify, 10 = very hard)", y = NULL,
       caption = caption) +
  base_theme

ggsave(file.path(base_dir, "output", "roo_ri_by_section.png"), p1,
       width = 9, height = 7, dpi = 200, bg = "white")

# ---- 2. By chapter, grouped by section ------------------------------------
chap <- aggregate(score ~ chapter + section, data = hs6, FUN = mean)
chap$band <- band_of(chap$score)
sec_order <- sections$name
chap$section <- factor(chap$section, levels = sec_order)
chap <- chap[order(chap$section, chap$chapter), ]
chap$chapter_f <- factor(chap$chapter, levels = rev(chap$chapter))

p2 <- ggplot(chap, aes(score, chapter_f, fill = band)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = formatC(score, format = "f", digits = 1)),
            hjust = -0.2, size = 2.4, colour = ink) +
  facet_grid(section ~ ., scales = "free_y", space = "free_y", switch = "y") +
  scale_fill_manual(values = setNames(band_cols, band_levels), drop = FALSE,
                    name = "Restrictiveness") +
  scale_x_continuous(limits = c(0, 10.8), breaks = c(0, 2, 4, 6, 8, 10), expand = c(0, 0)) +
  labs(title = "Rules-of-origin restrictiveness by HS chapter",
       subtitle = "MERCOSUR-Singapore FTA, chapters grouped by sector",
       x = "Restrictiveness index (1 = easy to qualify, 10 = very hard)", y = "HS chapter",
       caption = caption) +
  base_theme +
  theme(strip.placement = "outside",
        strip.text.y.left = element_text(angle = 0, hjust = 1, size = 8, colour = ink),
        axis.text.y = element_text(size = 6.5, colour = ink2),
        axis.title.y = element_text(colour = ink2, size = 9),
        panel.spacing.y = unit(3, "pt"))

ggsave(file.path(base_dir, "output", "roo_ri_by_chapter.png"), p2,
       width = 8, height = 16, dpi = 200, bg = "white")

cat("Saved:", file.path(base_dir, "output", "roo_ri_by_section.png"), "\n",
    "      ", file.path(base_dir, "output", "roo_ri_by_chapter.png"), "\n")
