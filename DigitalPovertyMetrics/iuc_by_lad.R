#!/usr/bin/env Rscript
# Internet User Classification (IUC) 2018 by local authority district (LAD) in
# England, 317 districts on 2019 boundaries:
#   1. diversity of IUC groups among each district's LSOAs
#        -> outputs/iuc_diversity_by_lad.csv
#           outputs/iuc_diversity_by_lad.svg
#   2. digital poverty score, before and after adjustment for IMD 2019 score
#        -> outputs/iuc_score_by_lad.csv
#           outputs/iuc_score_by_lad_summary.txt
#           outputs/iuc_score_by_lad.svg
#           outputs/iuc_score_by_lad_imd_adjusted.svg
#
# Run: Rscript iuc_by_lad.R   (inputs are fetched into data/ on first run)

library(ggplot2)   # saving .svg with ggsave() also needs the svglite package
library(sf)

# Work in this script's folder, so Rscript path/to/iuc_by_lad.R runs from anywhere.
# Rscript passes a space in the path as "~+~".
script_dir <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
script_dir <- dirname(gsub("~+~", " ", script_dir, fixed = TRUE))
if (length(script_dir)) setwd(script_dir)
source("iuc_data.R")
dir.create("outputs", showWarnings = FALSE)

# The IMD file gives each 2011 LSOA its 2019 district, so this join also
# assigns LSOAs to districts.
d <- merge(read_iuc_england(), read_imd(), by = "lsoa")
stopifnot(nrow(d) == 32844L)
lad_names <- tapply(d$lad, d$lad_code, function(x) x[1])   # named and ordered by district code
stopifnot(length(lad_names) == 317L)

# ---- 1. Diversity of IUC groups within each district -------------------------

n <- unclass(table(d$lad_code, d$group))   # districts x IUC groups, numbers of LSOAs
diversity <- diversity_table(n)            # the districts, then England
write.csv(
  cbind(lad_code = rownames(diversity), lad = c(lad_names[rownames(n)], "England"), diversity),
  "outputs/iuc_diversity_by_lad.csv", row.names = FALSE
)

# ---- 2. Digital poverty score, before and after adjustment for IMD score -----

# Each LSOA scores 0, 50 or 100 for its band. An area's score is the
# population-weighted mean of its LSOAs, the weighting used for the published
# district IMD average score: 0 = everyone lives in a low-band LSOA,
# 100 = everyone lives in a high-band LSOA.
band_value <- c(Low = 0, Medium = 50, High = 100)
d$value <- unname(band_value[as.character(d$band)])
wmean <- function(x, w) sum(x * w) / sum(w)

# Adjustment by indirect standardisation. An LSOA's expected value is the mean
# value of England's LSOAs in the same hundredth of the IMD ranking, that is,
# with much the same IMD score. A district's expected score is the
# population-weighted mean of its LSOAs' expected values, and its adjusted
# score is England's score plus the difference between its score and its
# expected score.
expected_within <- function(stratum) {
  reference <- sapply(split(d, stratum), function(x) wmean(x$value, x$population))
  unname(reference[as.character(stratum)])
}
d$expected <- expected_within(ceiling(100 * d$imd_rank / nrow(d)))

score_of <- function(x) {
  band_pct <- 100 * as.vector(xtabs(population ~ band, x)) / sum(x$population)
  names(band_pct) <- paste(band_levels, "digital poverty (% of population)")
  data.frame(
    lsoas = nrow(x), population = sum(x$population), t(band_pct),
    imd_score      = wmean(x$imd_score, x$population),
    score          = wmean(x$value, x$population),
    expected_score = wmean(x$expected, x$population),
    check.names = FALSE
  )
}
scores <- do.call(rbind, lapply(c(split(d, d$lad_code), list(E92000001 = d)), score_of))
scores$difference     <- scores$score - scores$expected_score
scores$adjusted_score <- scores["E92000001", "score"] + scores$difference
scores <- cbind(lad_code = rownames(scores), lad = c(lad_names, "England"), scores)

out <- scores
out[grep("% of population", names(out))] <- round(out[grep("% of population", names(out))], 1)
out$imd_score <- round(out$imd_score, 3)
out[c("score", "expected_score", "difference", "adjusted_score")] <-
  round(out[c("score", "expected_score", "difference", "adjusted_score")], 2)
write.csv(out, "outputs/iuc_score_by_lad.csv", row.names = FALSE)

england <- scores[scores$lad_code == "E92000001", ]
lad     <- scores[scores$lad_code != "E92000001", ]

# How far does the adjustment depend on how it is done?
by_decile <- sapply(
  split(data.frame(gap = d$value - expected_within(d$imd_decile), population = d$population), d$lad_code),
  function(x) wmean(x$gap, x$population)
)
straight_line <- lm(score ~ imd_score, lad)   # districts only, on the district IMD average score
unweighted    <- tapply(d$value, d$lad_code, mean)

ranked <- function(column, decreasing) {
  top <- lad[order(lad[[column]], decreasing = decreasing)[1:10], ]
  sprintf("  %-36s %5.1f", top$lad, top[[column]])
}
summary_lines <- c(
  "IUC 2018 digital poverty score by local authority district",
  sprintf(
    "England, %d districts (2019 boundaries), %s LSOAs (2011 boundaries)",
    nrow(lad), format(england$lsoas, big.mark = ",")
  ),
  "",
  "Score: population-weighted mean of LSOA band values (Low 0, Medium 50, High 100)",
  sprintf("  England                       %5.1f", england$score),
  sprintf("  Lowest district               %5.1f  %s", min(lad$score), lad$lad[which.min(lad$score)]),
  sprintf("  Median district               %5.1f", median(lad$score)),
  sprintf("  Highest district              %5.1f  %s", max(lad$score), lad$lad[which.max(lad$score)]),
  sprintf("  Standard deviation            %5.1f", sd(lad$score)),
  "",
  "Adjusted score: England's score plus the district's difference from the score",
  "expected from the IMD 2019 scores of its LSOAs (indirect standardisation on",
  "hundredths of the IMD ranking)",
  sprintf("  Lowest district               %5.1f  %s", min(lad$adjusted_score), lad$lad[which.min(lad$adjusted_score)]),
  sprintf("  Median district               %5.1f", median(lad$adjusted_score)),
  sprintf("  Highest district              %5.1f  %s", max(lad$adjusted_score), lad$lad[which.max(lad$adjusted_score)]),
  sprintf("  Standard deviation            %5.1f", sd(lad$adjusted_score)),
  "",
  "Correlation with the district IMD average score (Pearson, 317 districts)",
  sprintf("  Score                         %6.3f", cor(lad$score, lad$imd_score)),
  sprintf("  Adjusted score                %6.3f", cor(lad$adjusted_score, lad$imd_score)),
  sprintf("  Score with adjusted score     %6.3f", cor(lad$score, lad$adjusted_score)),
  "",
  "Sensitivity: correlation of the district differences from expected with",
  sprintf("  the same on deciles rather than hundredths of the IMD ranking       %6.3f", cor(lad$difference, by_decile)),
  sprintf("  residuals of a straight line of district score on IMD average score %6.3f", cor(lad$difference, resid(straight_line))),
  sprintf(
    "    (that line: score = %.1f + %.2f x IMD average score, R-squared %.2f)",
    coef(straight_line)[1], coef(straight_line)[2], summary(straight_line)$r.squared
  ),
  sprintf("Correlation of the score with the unweighted mean of LSOA values     %6.3f", cor(lad$score, unweighted)),
  sprintf(
    "Correlation of the score with the %% of population in the high band   %6.3f",
    cor(lad$score, lad[["High digital poverty (% of population)"]])
  ),
  "",
  "Highest scores", ranked("score", TRUE),
  "", "Lowest scores", ranked("score", FALSE),
  "", "Highest adjusted scores", ranked("adjusted_score", TRUE),
  "", "Lowest adjusted scores", ranked("adjusted_score", FALSE)
)
writeLines(summary_lines, "outputs/iuc_score_by_lad_summary.txt")
writeLines(summary_lines)

# ---- Maps --------------------------------------------------------------------

ons <- "https://services1.arcgis.com/ESMARspQHYMw9BZ9/arcgis/rest/services/"
boundary_file <- file.path(data_dir, "lad_dec_2019_en_buc.geojson")
if (!file.exists(boundary_file)) {
  download.file(
    paste0(
      ons, "Local_Authority_Districts_December_2019_UGCB_UK_2022/FeatureServer/0/query",
      "?where=lad19cd%20LIKE%20%27E%25%27&outFields=lad19cd,lad19nm&outSR=27700&geometryPrecision=0&f=geojson"
    ),
    boundary_file, mode = "wb", quiet = TRUE
  )
}
lads <- st_read(boundary_file, quiet = TRUE)   # British National Grid, generalised to 500 m
stopifnot(nrow(lads) == 317, setequal(lads$lad19cd, names(lad_names)))

# London's boroughs are too small to read at this scale, so they are drawn a
# second time, enlarged, in the North Sea.
london    <- lads[startsWith(lads$lad19cd, "E09"), ]
box       <- st_bbox(london)
inset_at  <- c(628000, 528000)   # centre of the enlarged copy (British National Grid, metres)
zoom      <- 2.8
enlarged  <- london
st_geometry(enlarged) <- st_set_crs(
  (st_geometry(london) - c(mean(box[c("xmin", "xmax")]), mean(box[c("ymin", "ymax")]))) * zoom + inset_at,
  st_crs(lads)
)
frame  <- st_bbox(enlarged) + c(-6000, -6000, 6000, 6000)
shapes <- rbind(lads, enlarged)

ink      <- "#191919"
ink_soft <- "#666666"
blues    <- c("#84b9f3", "#519ced", "#257de0", "#1b64be", "#0f4a96")   # one hue, even lightness steps

# Choropleth of one value per district in five classes, darker for higher.
lad_map <- function(values, breaks, legend_title, title, subtitle, sources, file) {
  stopifnot(length(breaks) == 4, setequal(names(values), names(lad_names)))
  classes <- function(v) cut(v, c(-Inf, breaks, Inf), right = FALSE)
  key <- sprintf(
    "%s (%d)",
    c(paste("Under", breaks[1]), paste(breaks[-4], "to under", breaks[-1]), paste(breaks[4], "or over")),
    table(classes(values))
  )
  shapes$class <- classes(values[shapes$lad19cd])
  levels(shapes$class) <- key

  map <- ggplot(shapes) +
    geom_sf(aes(fill = class), colour = "white", linewidth = 0.12, show.legend = TRUE) +
    annotate(
      "rect", xmin = frame[["xmin"]], xmax = frame[["xmax"]], ymin = frame[["ymin"]], ymax = frame[["ymax"]],
      fill = NA, colour = "#c2c2c2", linewidth = 0.3
    ) +
    annotate(
      "text", x = frame[["xmin"]], y = frame[["ymax"]] + 7000, label = "London, enlarged",
      hjust = 0, vjust = 0, size = 3, colour = ink_soft, family = "Arial"
    ) +
    scale_fill_manual(
      values = setNames(blues, key), drop = FALSE, name = legend_title, guide = guide_legend(reverse = TRUE)
    ) +
    coord_sf(xlim = c(82000, 720000), datum = NA) +
    labs(
      title = title, subtitle = subtitle, x = NULL, y = NULL,
      caption = paste(
        "Districts: England's 317 local authority districts, 2019 boundaries. LSOAs: 2011 boundaries.",
        sources,
        "Boundaries: Office for National Statistics, Open Government Licence v3.",
        "Contains OS data © Crown copyright and database right 2026.",
        sep = "\n"
      )
    ) +
    theme_void(base_size = 11, base_family = "Arial") +
    theme(
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.title = element_text(face = "bold", colour = ink, size = 13),
      plot.subtitle = element_text(colour = ink_soft, size = 9.5, margin = margin(t = 4, b = 8)),
      plot.caption = element_text(colour = ink_soft, hjust = 0, size = 8, margin = margin(t = 8)),
      legend.title = element_text(colour = ink_soft, size = 9),
      legend.text = element_text(colour = ink_soft, size = 9),
      legend.key.size = unit(0.95, "lines"),
      legend.position = "inside",
      legend.position.inside = c(0.02, 0.98),
      legend.justification = c(0, 1),
      plot.background = element_rect(fill = "white", colour = NA),
      plot.margin = margin(14, 14, 10, 14)
    )
  ggsave(file, map, width = 6.6, height = 8)
}

iuc_source <- "Data: Alexiou and Singleton (2018), Internet User Classification, CDRC/GeoDS; Open Government Licence v3."
imd_source <- "Deprivation and populations: English Indices of Deprivation 2019, MHCLG; Open Government Licence v3."

lad_map(
  setNames(diversity$effective_groups[seq_len(nrow(n))], rownames(n)), c(4, 5, 6, 7),
  legend_title = "Effective number\nof IUC groups\n(count of districts)",
  title = "Diversity of Internet User Classification groups by district",
  subtitle = paste(
    "Effective number of IUC 2018 groups among each district's LSOAs (exponential of Shannon entropy):",
    sprintf(
      "1 = every LSOA in one group, 10 = all ten groups equally common. England as a whole = %.1f",
      diversity["E92000001", "effective_groups"]
    ),
    sep = "\n"
  ),
  sources = iuc_source,
  file = "outputs/iuc_diversity_by_lad.svg"
)

score_breaks <- c(40, 50, 60, 70)   # the same classes before and after adjustment
lad_map(
  setNames(lad$score, lad$lad_code), score_breaks,
  legend_title = "Digital poverty score\n(count of districts)",
  title = "Digital poverty score by local authority district",
  subtitle = paste(
    "Internet User Classification 2018: population-weighted mean of each district's LSOAs, scoring",
    sprintf("low digital poverty 0, medium 50 and high 100. England = %.1f", england$score),
    sep = "\n"
  ),
  sources = paste(iuc_source, imd_source, sep = "\n"),
  file = "outputs/iuc_score_by_lad.svg"
)
lad_map(
  setNames(lad$adjusted_score, lad$lad_code), score_breaks,
  legend_title = "Adjusted digital\npoverty score\n(count of districts)",
  title = "Digital poverty score adjusted for deprivation",
  subtitle = paste(
    sprintf("England's score (%.1f) plus the difference between each district's score and the score", england$score),
    "expected from the IMD 2019 scores of its LSOAs. Same classes as the unadjusted map",
    sep = "\n"
  ),
  sources = paste(iuc_source, imd_source, sep = "\n"),
  file = "outputs/iuc_score_by_lad_imd_adjusted.svg"
)
