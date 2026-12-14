#!/usr/bin/env Rscript
# Internet User Classification (IUC) 2018 by LSOA in England:
#   1. bar chart of the number of LSOAs in each of the ten IUC groups, in three
#      bands of digital poverty           -> outputs/iuc_groups_england.svg
#   2. 3 x 3 Pearson chi-square test of digital poverty band against tertile
#      of IMD 2019 rank                   -> outputs/iuc_band_by_imd_tertile.txt
#
# Run: Rscript iuc_by_imd.R   (inputs are fetched into data/ on first run)

library(ggplot2)   # saving .svg with ggsave() also needs the svglite package

# Work in this script's folder, so Rscript path/to/iuc_by_imd.R runs from anywhere.
script_dir <- dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))
if (length(script_dir)) setwd(script_dir)
source("iuc_data.R")
dir.create("outputs", showWarnings = FALSE)

eng <- read_iuc_england()

# ---- 1. LSOAs per IUC group, in bands of digital poverty --------------------

counts <- data.frame(group = levels(eng$group), n = as.integer(table(eng$group)))
counts$band <- factor(unname(iuc_bands[counts$group]), levels = band_levels)
counts <- counts[order(counts$band), ]   # low to high; published order within a band

band_n <- tapply(counts$n, counts$band, sum)[as.character(counts$band)]
counts$panel <- sprintf(
  "%s digital poverty: %s LSOAs (%.1f%%)",
  counts$band, format(band_n, big.mark = ",", trim = TRUE), 100 * band_n / sum(counts$n)
)
counts$panel <- factor(counts$panel, levels = unique(counts$panel))
counts$group <- factor(counts$group, levels = rev(counts$group))   # first group at the top

ink       <- "#191919"
ink_soft  <- "#666666"
band_fill <- c(Low = "#84b9f3", Medium = "#257de0", High = "#0e3d7e")   # one hue; darker = more digital poverty

chart <- ggplot(counts, aes(n, group, fill = band)) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = format(n, big.mark = ",", trim = TRUE)),
    hjust = 0, nudge_x = 70, size = 3.3, colour = ink, family = "Arial"
  ) +
  facet_wrap(vars(panel), ncol = 1, scales = "free_y", space = "free_y") +
  scale_fill_manual(values = band_fill, guide = "none") +
  scale_x_continuous(labels = scales::label_comma(), expand = expansion(mult = c(0, 0.1))) +
  labs(
    title = "Internet User Classification 2018: LSOAs in England by digital poverty band",
    subtitle = sprintf(
      "Number of Lower-layer Super Output Areas (n = %s) in each of the ten IUC groups",
      format(nrow(eng), big.mark = ",")
    ),
    x = "Number of LSOAs", y = NULL,
    caption = paste(
      "Data: Alexiou and Singleton (2018), Internet User Classification, CDRC/GeoDS; Open Government Licence v3.",
      "The low, medium and high bands group the IUC groups by their published descriptions; they are not part of the IUC.",
      sep = "\n"
    )
  ) +
  theme_minimal(base_size = 11, base_family = "Arial") +
  theme(
    plot.title.position = "plot",
    plot.caption.position = "plot",
    plot.title = element_text(face = "bold", colour = ink, size = 13),
    plot.subtitle = element_text(colour = ink_soft, margin = margin(b = 10)),
    plot.caption = element_text(colour = ink_soft, hjust = 0, size = 8, margin = margin(t = 10)),
    strip.text = element_text(face = "bold", colour = ink, hjust = 0, size = 10.5),
    axis.text.y = element_text(colour = ink, size = 10),
    axis.text.x = element_text(colour = ink_soft),
    axis.title.x = element_text(colour = ink_soft, size = 9.5),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(colour = "#e7e7e7", linewidth = 0.3),
    plot.background = element_rect(fill = "white", colour = NA),
    plot.margin = margin(14, 18, 10, 14)
  )

ggsave("outputs/iuc_groups_england.svg", chart, width = 8, height = 5.8)

# ---- 2. Digital poverty band by tertile of IMD 2019 rank --------------------

# English Indices of Deprivation 2019, File 7 (all scores, ranks and deciles).
imd_url <- paste0(
  "https://assets.publishing.service.gov.uk/media/5dc407b440f0b6379a7acc8d/",
  "File_7_-_All_IoD2019_Scores__Ranks__Deciles_and_Population_Denominators_3.csv"
)
imd_file <- file.path(data_dir, basename(imd_url))
if (!file.exists(imd_file)) {
  options(timeout = max(300, getOption("timeout")))
  download.file(imd_url, imd_file, mode = "wb")
}
imd <- read.csv(imd_file, check.names = FALSE)
imd <- data.frame(
  lsoa     = imd[["LSOA code (2011)"]],
  imd_rank = imd[["Index of Multiple Deprivation (IMD) Rank (where 1 is most deprived)"]]
)

# Both files use 2011 LSOAs, so the join is one-to-one.
d <- merge(eng, imd, by = "lsoa")
stopifnot(nrow(d) == nrow(eng), nrow(d) == nrow(imd))

d$imd_tertile <- cut(
  d$imd_rank, quantile(d$imd_rank, 0:3 / 3), include.lowest = TRUE,
  labels = c("Most deprived third", "Middle third", "Least deprived third")
)

tab  <- table("IMD 2019 tertile" = d$imd_tertile, "Digital poverty band" = d$band)
test <- chisq.test(tab)   # Pearson; no continuity correction beyond 2 x 2
cramers_v <- function(tab, test) sqrt(unname(test$statistic) / (sum(tab) * (min(dim(tab)) - 1)))

# How far does the result depend on the band placements most open to argument?
moves <- list(
  "Youthful Urban Fringe moved to the low band"    = c("Youthful Urban Fringe" = "Low"),
  "Youthful Urban Fringe moved to the high band"   = c("Youthful Urban Fringe" = "High"),
  "e-Rational Utilitarians moved to the low band"  = c("e-Rational Utilitarians" = "Low"),
  "e-Rational Utilitarians moved to the high band" = c("e-Rational Utilitarians" = "High"),
  "Digital Seniors moved to the high band"         = c("Digital Seniors" = "High")
)
sensitivity <- sapply(moves, function(move) {
  bands    <- replace(iuc_bands, names(move), move)
  alt      <- table(d$imd_tertile, factor(bands[as.character(d$group)], levels = band_levels))
  alt_test <- chisq.test(alt)
  sprintf("chi-square = %.1f, Cramer's V = %.3f", alt_test$statistic, cramers_v(alt, alt_test))
})

results <- c(
  "IUC 2018 digital poverty band by tertile of IMD 2019 rank",
  sprintf("England, %s LSOAs (2011 boundaries)", format(sum(tab), big.mark = ",")),
  "",
  "Observed counts",
  capture.output(print(addmargins(tab))),
  "",
  "Row percentages: band mix within each IMD tertile",
  capture.output(print(round(100 * prop.table(tab, 1), 1))),
  "",
  "Expected counts under independence",
  capture.output(print(round(test$expected, 1))),
  "",
  sprintf(
    "Pearson chi-square = %.1f, df = %d, p %s",
    test$statistic, test$parameter,
    if (test$p.value < 2.2e-16) "< 2.2e-16" else sprintf("= %.3g", test$p.value)
  ),
  sprintf("Cramer's V = %.3f", cramers_v(tab, test)),
  "",
  "Adjusted (standardised) residuals",
  capture.output(print(round(test$stdres, 1))),
  "",
  "Sensitivity to band placement: the same test with one IUC group moved",
  paste0("  ", format(paste0(names(sensitivity), ":")), " ", sensitivity)
)
writeLines(results, "outputs/iuc_band_by_imd_tertile.txt")
writeLines(results)
