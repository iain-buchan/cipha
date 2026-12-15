# Shared by the scripts in this folder: read (fetching on first run) the
# Internet User Classification (IUC) 2018 and the English Indices of Deprivation
# 2019 for England's LSOAs, and measure the diversity of IUC groups and the
# digital poverty score of larger areas. Sources and licences are in
# README.md, "Data".

data_dir <- "data"

# The ten IUC 2018 groups in their published order (GRP_CD 1 to 10), each
# assigned to a band of digital poverty from its published description.
# The bands are this project's grouping; they are not part of the IUC.
iuc_bands <- c(
  "e-Cultural Creators"           = "Low",
  "e-Professionals"               = "Low",
  "e-Veterans"                    = "Low",
  "Youthful Urban Fringe"         = "Medium",
  "e-Rational Utilitarians"       = "Medium",
  "e-Mainstream"                  = "Medium",
  "Passive and Uncommitted Users" = "High",
  "Digital Seniors"               = "Medium",
  "Settled Offline Communities"   = "High",
  "e-Withdrawn"                   = "High"
)
band_levels <- c("Low", "Medium", "High")

# The official file needs a free sign-in at
# https://data.geods.ac.uk/dataset/internet-user-classification
# Save it as data/iuc2018.csv and it is used in preference. Otherwise the same
# table is read from a public copy on ArcGIS Online and cached in data/.
iuc_official     <- file.path(data_dir, "iuc2018.csv")
iuc_public_copy  <- file.path(data_dir, "iuc2018_arcgis_public_copy.csv")
iuc_public_layer <- paste0(
  "https://services-eu1.arcgis.com/hhALtCRlnvY7y8d3/arcgis/rest/services/",
  "Internet_User_Classification/FeatureServer/0"
)

# Every row of an ArcGIS REST layer or table, without geometry. A service
# returns at most 2,000 rows per request, so page through in object-ID order.
arcgis_rows <- function(layer, fields, where = "1=1", page = 2000L) {
  oid    <- jsonlite::fromJSON(paste0(layer, "?f=json"))$objectIdField
  pages  <- list()
  offset <- 0L
  repeat {
    res <- jsonlite::fromJSON(sprintf(
      paste0(
        "%s/query?where=%s&outFields=%s&returnGeometry=false&orderByFields=%s",
        "&resultOffset=%d&resultRecordCount=%d&f=json"
      ),
      layer, utils::URLencode(where, reserved = TRUE), paste(fields, collapse = ","),
      oid, offset, page
    ))
    if (!is.null(res$error)) stop("ArcGIS query failed: ", res$error$message)
    rows <- res$features$attributes
    if (is.null(rows) || nrow(rows) == 0L) break
    pages[[length(pages) + 1L]] <- rows
    offset <- offset + nrow(rows)
    if (nrow(rows) < page && !isTRUE(res$exceededTransferLimit)) break
  }
  do.call(rbind, pages)
}

read_iuc_england <- function() {
  dir.create(data_dir, showWarnings = FALSE)
  path <- iuc_official
  if (!file.exists(path)) {
    path <- iuc_public_copy
    if (!file.exists(path)) {
      message(iuc_official, " not found: fetching the public ArcGIS Online copy")
      iuc <- arcgis_rows(iuc_public_layer, c("SHP_ID", "LSOA11_CD", "LSOA11_NM", "GRP_CD", "GRP_LABEL"))
      write.csv(iuc[order(iuc$SHP_ID), ], path, row.names = FALSE)
    }
  }
  message("IUC 2018 read from ", path)

  iuc <- read.csv(path, fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
  # The table has been published with both LSOA11_CD and LSOA11CD style names.
  names(iuc) <- toupper(gsub("[^A-Za-z0-9]", "", names(iuc)))

  eng <- data.frame(lsoa = iuc$LSOA11CD, group = trimws(iuc$GRPLABEL))
  eng <- eng[grepl("^E01", eng$lsoa), ]
  stopifnot(
    nrow(eng) == 32844L,          # every 2011 LSOA in England, once each
    !anyDuplicated(eng$lsoa),
    all(eng$group %in% names(iuc_bands))
  )
  eng$group <- factor(eng$group, levels = names(iuc_bands))
  eng$band  <- factor(unname(iuc_bands[as.character(eng$group)]), levels = band_levels)
  rownames(eng) <- NULL
  eng
}

# English Indices of Deprivation 2019, File 7: scores, ranks, deciles and
# population denominators for every 2011 LSOA, with its 2019 local authority
# district (LAD).
imd_url <- paste0(
  "https://assets.publishing.service.gov.uk/media/5dc407b440f0b6379a7acc8d/",
  "File_7_-_All_IoD2019_Scores__Ranks__Deciles_and_Population_Denominators_3.csv"
)

read_imd <- function() {
  dir.create(data_dir, showWarnings = FALSE)
  imd_file <- file.path(data_dir, basename(imd_url))
  if (!file.exists(imd_file)) {
    options(timeout = max(300, getOption("timeout")))
    download.file(imd_url, imd_file, mode = "wb")
  }
  imd <- read.csv(imd_file, check.names = FALSE)
  imd <- data.frame(
    lsoa       = imd[["LSOA code (2011)"]],
    lad_code   = imd[["Local Authority District code (2019)"]],
    lad        = imd[["Local Authority District name (2019)"]],
    imd_score  = imd[["Index of Multiple Deprivation (IMD) Score"]],
    imd_rank   = imd[["Index of Multiple Deprivation (IMD) Rank (where 1 is most deprived)"]],
    imd_decile = imd[["Index of Multiple Deprivation (IMD) Decile (where 1 is most deprived 10% of LSOAs)"]],
    population = imd[["Total population: mid 2015 (excluding prisoners)"]]
  )
  stopifnot(nrow(imd) == 32844L, !anyDuplicated(imd$lsoa), !anyNA(imd))
  imd
}

# Diversity of IUC groups among the LSOAs of each area.
diversity_of <- function(n) {   # n: areas x IUC groups, numbers of LSOAs
  p <- n / rowSums(n)
  shannon <- -rowSums(ifelse(p > 0, p * log(p), 0))
  data.frame(
    lsoas = as.integer(rowSums(n)),
    # Hill number of order 1: from 1 (every LSOA in one group) to 10 (all ten equally common)
    effective_groups = exp(shannon),
    shannon          = shannon,
    gini_simpson     = 1 - rowSums(p^2)
  )
}

# Table for output: each area, then England as a whole (E92000001) for
# comparison, with diversity indices, band shares and group shares.
diversity_table <- function(n) {
  n <- rbind(n, E92000001 = colSums(n))
  shares <- round(100 * n / rowSums(n), 1)
  colnames(shares) <- paste(colnames(shares), "(% of LSOAs)")
  band_n <- t(rowsum(t(n), iuc_bands[colnames(n)]))[, band_levels]   # areas x digital poverty bands
  band_shares <- round(100 * band_n / rowSums(band_n), 1)
  colnames(band_shares) <- paste(band_levels, "digital poverty (% of LSOAs)")
  indices <- diversity_of(n)
  indices[c("effective_groups", "shannon", "gini_simpson")] <- round(indices[c("effective_groups", "shannon", "gini_simpson")], 3)
  cbind(indices, band_shares, shares)
}

# ---- Digital poverty score ---------------------------------------------------

# Each LSOA scores 0, 50 or 100 for its band. An area's score is the
# population-weighted mean of its LSOAs, the weighting used for the published
# district IMD average score: 0 = everyone lives in a low-band LSOA,
# 100 = everyone lives in a high-band LSOA.
band_value <- c(Low = 0, Medium = 50, High = 100)
wmean <- function(x, w) sum(x * w) / sum(w)

# For each LSOA of d, the population-weighted mean value of the LSOAs of d in
# the same stratum.
expected_within <- function(d, stratum) {
  reference <- sapply(split(d, stratum), function(x) wmean(x$value, x$population))
  unname(reference[as.character(stratum)])
}

# England's LSOAs with their IUC band, IMD fields, value and expected value.
# Scores are adjusted for IMD score by indirect standardisation: an LSOA's
# expected value is the mean value of England's LSOAs in the same hundredth of
# the IMD ranking, that is, with much the same IMD score.
read_lsoa_scores <- function() {
  d <- merge(read_iuc_england(), read_imd(), by = "lsoa")
  stopifnot(nrow(d) == 32844L)
  d$value    <- unname(band_value[as.character(d$band)])
  d$expected <- expected_within(d, ceiling(100 * d$imd_rank / nrow(d)))
  d
}

# Scores of larger areas: `area` gives the area code of each LSOA of d. One row
# per area, then England (E92000001). The expected score is the
# population-weighted mean of the LSOAs' expected values, and the adjusted
# score is England's score plus the difference between score and expected score.
score_table <- function(d, area) {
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
  scores <- do.call(rbind, lapply(c(split(d, area), list(E92000001 = d)), score_of))
  scores$difference     <- scores$score - scores$expected_score
  scores$adjusted_score <- scores["E92000001", "score"] + scores$difference
  scores
}

# A score table rounded for output.
round_scores <- function(scores) {
  pct <- grep("% of population", names(scores))
  scores[pct] <- round(scores[pct], 1)
  scores$imd_score <- round(scores$imd_score, 3)
  four <- c("score", "expected_score", "difference", "adjusted_score")
  scores[four] <- round(scores[four], 2)
  scores
}
