# Shared by the scripts in this folder: locate (or fetch) the Internet User
# Classification (IUC) 2018 and return England's LSOAs with their IUC group
# and digital poverty band. Sources and licences are in README.md, "Data".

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
