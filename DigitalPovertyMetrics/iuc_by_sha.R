#!/usr/bin/env Rscript
# Internet User Classification (IUC) 2018 by region, England's ten former
# Strategic Health Authorities (SHAs, 2006-13):
#   1. diversity of IUC groups among each region's LSOAs
#        -> outputs/iuc_diversity_by_sha.csv
#           outputs/iuc_diversity_by_sha.svg
#   2. digital poverty score, before and after adjustment for IMD 2019 score
#        -> outputs/iuc_score_by_sha.csv
#           outputs/iuc_score_by_sha.svg
#           outputs/iuc_score_by_sha_imd_adjusted.svg
#
# Run: Rscript iuc_by_sha.R   (inputs are fetched into data/ on first run)

library(ggplot2)   # saving .svg with ggsave() also needs the svglite package
library(sf)

# Work in this script's folder, so Rscript path/to/iuc_by_sha.R runs from anywhere.
# Rscript passes a space in the path as "~+~".
script_dir <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
script_dir <- dirname(gsub("~+~", " ", script_dir, fixed = TRUE))
if (length(script_dir)) setwd(script_dir)
source("iuc_data.R")
dir.create("outputs", showWarnings = FALSE)

ons <- "https://services1.arcgis.com/ESMARspQHYMw9BZ9/arcgis/rest/services/"

# ---- LSOA to SHA -------------------------------------------------------------

# ONS publishes a best-fit lookup from 2011 output areas (OAs) to SHAs and an
# exact-fit lookup from OAs to LSOAs. Each LSOA takes the SHA of most of its OAs.
lookup_file <- file.path(data_dir, "lsoa11_sha11_lookup.csv")
if (!file.exists(lookup_file)) {
  message("Building the LSOA to SHA lookup from two ONS output-area lookups (takes a few minutes)")
  oa_sha <- arcgis_rows(
    paste0(ons, "OA11_PCO11_SHA11_EW_LU_5486e0c3ce704335ba9ce14a025afc9b/FeatureServer/0"),
    c("OA11CD", "SHA11CD", "SHA11NM"), where = "OA11CD LIKE 'E%'"
  )
  oa_lsoa <- arcgis_rows(
    paste0(ons, "OA11_LSOA11_MSOA11_LAD11_EW_LUv2_b3fe7c68f4b2420185eaff6284d4c125/FeatureServer/0"),
    c("OA11CD", "LSOA11CD"), where = "OA11CD LIKE 'E%'"
  )
  oa <- merge(oa_lsoa, oa_sha, by = "OA11CD")
  stopifnot(nrow(oa) == nrow(oa_lsoa), nrow(oa) == nrow(oa_sha), !anyNA(oa$SHA11CD))

  oas <- unclass(table(oa$LSOA11CD, oa$SHA11CD))   # LSOAs x SHAs: number of OAs
  sha_names <- unique(oa[c("SHA11CD", "SHA11NM")])
  lookup <- data.frame(lsoa = rownames(oas), sha_code = colnames(oas)[max.col(oas, ties.method = "first")])
  lookup$sha        <- sha_names$SHA11NM[match(lookup$sha_code, sha_names$SHA11CD)]
  lookup$oas        <- as.integer(rowSums(oas))
  lookup$oas_in_sha <- as.integer(apply(oas, 1, max))
  write.csv(lookup, lookup_file, row.names = FALSE)
}
lookup <- read.csv(lookup_file)
message(sum(lookup$oas_in_sha < lookup$oas), " LSOAs have output areas in more than one SHA")

d <- merge(read_lsoa_scores(), lookup[c("lsoa", "sha_code", "sha")], by = "lsoa")
stopifnot(nrow(d) == 32844L)

# ---- 1. Diversity of IUC groups within each SHA ------------------------------

n <- unclass(table(d$sha_code, d$group))   # SHAs (north to south by code) x IUC groups
diversity <- data.frame(sha_code = rownames(n), sha = d$sha[match(rownames(n), d$sha_code)], diversity_of(n))

# Table for output: the ten SHAs, then England as a whole for comparison.
out <- cbind(sha_code = c(rownames(n), "E92000001"), sha = c(diversity$sha, "England"), diversity_table(n))
write.csv(out, "outputs/iuc_diversity_by_sha.csv", row.names = FALSE)
print(out[1:6], row.names = FALSE)

# ---- 2. Digital poverty score, before and after adjustment for IMD score -----

# The score, and its adjustment by indirect standardisation, are defined in
# iuc_data.R.
scores <- score_table(d, d$sha_code)
scores <- cbind(sha_code = rownames(scores), sha = c(diversity$sha, "England"), scores)
write.csv(round_scores(scores), "outputs/iuc_score_by_sha.csv", row.names = FALSE)
print(
  round_scores(scores)[c("sha", "imd_score", "score", "expected_score", "difference", "adjusted_score")],
  row.names = FALSE
)

# ---- Maps --------------------------------------------------------------------

# ONS publishes boundaries for the 28 SHAs of 2002-06, which merged whole into
# the ten SHAs of 2006-13.
sha_of_sha05 <- c(
  "Northumberland, Tyne & Wear" = "North East",
  "County Durham and Tees Valley" = "North East",
  "Cumbria and Lancashire" = "North West",
  "Greater Manchester" = "North West",
  "Cheshire & Merseyside" = "North West",
  "North and East Yorkshire and Northern Lincolnshire" = "Yorkshire and the Humber",
  "West Yorkshire" = "Yorkshire and the Humber",
  "South Yorkshire" = "Yorkshire and the Humber",
  "Trent" = "East Midlands",
  "Leicestershire, Northamptonshire and Rutland" = "East Midlands",
  "Shropshire and Staffordshire" = "West Midlands",
  "Birmingham and the Black Country" = "West Midlands",
  "West Midlands South" = "West Midlands",
  "Norfolk, Suffolk and Cambridgeshire" = "East of England",
  "Bedfordshire and Hertfordshire" = "East of England",
  "Essex" = "East of England",
  "North West London" = "London",
  "North Central London" = "London",
  "North East London" = "London",
  "South East London" = "London",
  "South West London" = "London",
  "Kent and Medway" = "South East Coast",
  "Surrey and Sussex" = "South East Coast",
  "Thames Valley" = "South Central",
  "Hampshire and Isle of Wight" = "South Central",
  "Avon, Gloucestershire and Wiltshire" = "South West",
  "South West Peninsula" = "South West",
  "Dorset and Somerset" = "South West"
)

boundary_file <- file.path(data_dir, "sha_dec_2005_en_bgc.geojson")
if (!file.exists(boundary_file)) {
  download.file(
    paste0(
      ons, "SHA_DEC_2005_EN_BGC/FeatureServer/0/query?where=1%3D1&outFields=SHA05CD,SHA05NM",
      "&outSR=27700&geometryPrecision=0&f=geojson"
    ),
    boundary_file, mode = "wb", quiet = TRUE
  )
}
sha05 <- st_read(boundary_file, quiet = TRUE)   # British National Grid
stopifnot(nrow(sha05) == 28, setequal(sha05$SHA05NM, names(sha_of_sha05)))
sha05$sha <- unname(sha_of_sha05[sha05$SHA05NM])

regions <- st_sf(
  sha = diversity$sha,
  geometry = do.call(c, lapply(diversity$sha, function(s) st_union(st_geometry(sha05)[sha05$sha == s])))
)
regions <- st_simplify(regions, dTolerance = 300)   # metres; plenty for a national map
regions <- merge(regions, diversity, by = "sha")

# Label anchors (British National Grid, metres). London is too small to hold
# its label, which sits offshore on a leader line.
label_at <- rbind(
  "North East"               = c(405000, 565000),
  "North West"               = c(342000, 520000),
  "Yorkshire and the Humber" = c(447000, 462000),
  "East Midlands"            = c(480000, 335000),
  "West Midlands"            = c(385000, 290000),
  "East of England"          = c(590000, 275000),
  "London"                   = c(672000, 202000),
  "South East Coast"         = c(592000, 148000),
  "South Central"            = c(462000, 192000),
  "South West"               = c(300000, 115000)
)
stopifnot(setequal(rownames(label_at), diversity$sha))
labels <- data.frame(diversity, X = label_at[diversity$sha, 1], Y = label_at[diversity$sha, 2])
london <- st_coordinates(st_point_on_surface(st_geometry(regions)[regions$sha == "London"]))

ink      <- "#191919"
ink_soft <- "#666666"
blues    <- c("#84b9f3", "#519ced", "#257de0", "#1b64be", "#0f4a96")   # one hue, even lightness steps; darker = higher

# Map of one value per region, labelled with the region and its value. `limits`
# fixes the ends of the colour scale, so that two maps can share one.
region_map <- function(values, legend_title, title, subtitle, sources, file, limits = NULL) {
  stopifnot(setequal(names(values), regions$sha))
  regions$value <- values[regions$sha]
  labels$text <- sprintf(
    "%s\n%.1f",
    sapply(labels$sha, function(s) paste(strwrap(s, 14), collapse = "\n")), values[labels$sha]
  )

  map <- ggplot(regions) +
    geom_sf(aes(fill = value), colour = "white", linewidth = 0.5) +
    annotate(
      "segment", x = london[1], y = london[2], xend = label_at["London", 1] - 24000, yend = label_at["London", 2],
      colour = ink, linewidth = 0.3
    ) +
    annotate("point", x = london[1], y = london[2], colour = ink, size = 0.8) +
    geom_label(
      data = labels, aes(X, Y, label = text),
      size = 2.9, lineheight = 0.95, colour = ink, family = "Arial",
      fill = "white", alpha = 0.85, linewidth = 0, label.padding = unit(0.18, "lines")
    ) +
    scale_fill_gradientn(colours = blues, name = legend_title, limits = limits) +
    coord_sf(xlim = c(82000, 705000), datum = NA) +
    labs(
      title = title, subtitle = subtitle, x = NULL, y = NULL,
      caption = paste(
        "Regions: England's ten Strategic Health Authorities of 2006-13. LSOAs: 2011 boundaries.",
        sources,
        "Lookups and boundaries: Office for National Statistics, Open Government Licence v3.",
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

region_map(
  setNames(diversity$effective_groups, diversity$sha),
  legend_title = "Effective number\nof IUC groups",
  title = "Diversity of Internet User Classification groups by region",
  subtitle = paste(
    "Effective number of IUC 2018 groups among each region's LSOAs (exponential of Shannon entropy):",
    "1 = every LSOA in one group, 10 = all ten groups equally common",
    sep = "\n"
  ),
  sources = iuc_source,
  file = "outputs/iuc_diversity_by_sha.svg"
)

england <- scores[scores$sha_code == "E92000001", ]
region  <- scores[scores$sha_code != "E92000001", ]
score_limits <- c(40, 75)   # one colour scale for both score maps
stopifnot(range(region$score, region$adjusted_score) >= score_limits[1], range(region$score, region$adjusted_score) <= score_limits[2])

region_map(
  setNames(region$score, region$sha),
  legend_title = "Digital poverty\nscore",
  title = "Digital poverty score by region",
  subtitle = paste(
    "Population-weighted mean of LSOA scores: low digital poverty 0, medium 50, high 100",
    sprintf("(Internet User Classification 2018). England scores %.1f", england$score),
    sep = "\n"
  ),
  sources = paste(iuc_source, "Populations: English Indices of Deprivation 2019, MHCLG; Open Government Licence v3.", sep = "\n"),
  file = "outputs/iuc_score_by_sha.svg",
  limits = score_limits
)

region_map(
  setNames(region$adjusted_score, region$sha),
  legend_title = "Adjusted digital\npoverty score",
  title = "Digital poverty score adjusted for deprivation, by region",
  subtitle = paste(
    sprintf("England's score (%.1f) plus the difference between each region's score and the score expected", england$score),
    "from the IMD 2019 scores of its LSOAs (low digital poverty scores 0, medium 50 and high 100)",
    sep = "\n"
  ),
  sources = paste(iuc_source, imd_source, sep = "\n"),
  file = "outputs/iuc_score_by_sha_imd_adjusted.svg",
  limits = score_limits
)
