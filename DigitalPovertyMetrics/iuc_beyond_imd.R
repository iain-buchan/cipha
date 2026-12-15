#!/usr/bin/env Rscript
# Is there a geographical pattern of digital poverty beyond deprivation?
# Tests on what is left of the digital poverty score (iuc_data.R) after
# adjustment for IMD 2019, written to outputs/iuc_beyond_imd.txt:
#   1. how much of the variation between LSOAs goes with IMD, and how much of
#      the rest lies between districts and regions
#   2. whether district differences are larger than chance, and cluster on the map
#   3. whether the pattern survives other placements of the IUC groups in bands
#   4. whether it survives adjustment for the seven IMD domains, and how much of
#      it goes with rurality and age
#
# Run: Rscript iuc_beyond_imd.R   (after iuc_by_lad.R and iuc_by_sha.R, which
# fetch the district boundaries and build the LSOA to SHA lookup)

library(sf)
library(splines)

# Work in this script's folder, so Rscript path/to/iuc_beyond_imd.R runs from anywhere.
# Rscript passes a space in the path as "~+~".
script_dir <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
script_dir <- dirname(gsub("~+~", " ", script_dir, fixed = TRUE))
if (length(script_dir)) setwd(script_dir)
source("iuc_data.R")

boundary_file <- file.path(data_dir, "lad_dec_2019_en_buc.geojson")
lookup_file   <- file.path(data_dir, "lsoa11_sha11_lookup.csv")
if (!file.exists(boundary_file)) stop("Run iuc_by_lad.R first: it fetches ", boundary_file)
if (!file.exists(lookup_file)) stop("Run iuc_by_sha.R first: it builds ", lookup_file)

# ---- Data --------------------------------------------------------------------

d <- merge(read_lsoa_scores(), read.csv(lookup_file)[c("lsoa", "sha")], by = "lsoa")

# Rural-Urban Classification 2011 of LSOAs.
ruc_file <- file.path(data_dir, "lsoa11_ruc11.csv")
if (!file.exists(ruc_file)) {
  ruc <- arcgis_rows(
    paste0(
      "https://services1.arcgis.com/ESMARspQHYMw9BZ9/arcgis/rest/services/",
      "Rural%20Urban%20Classification%20(2011)%20of%20Lower%20Layer%20Super%20Output%20Areas",
      "%20in%20England%20and%20Wales_new/FeatureServer/0"
    ),
    c("LSOA11CD", "RUC11CD", "RUC11"), where = "LSOA11CD LIKE 'E%'"
  )
  write.csv(ruc, ruc_file, row.names = FALSE)
}
ruc <- read.csv(ruc_file)
d <- merge(d, data.frame(lsoa = ruc$LSOA11CD, ruc = trimws(ruc$RUC11)), by = "lsoa")

# Domain ranks and the share of residents aged 60 and over, from the IMD file.
f7 <- read.csv(file.path(data_dir, basename(imd_url)), check.names = FALSE)
f7 <- f7[match(d$lsoa, f7[["LSOA code (2011)"]]), ]
domains <- c(
  "Income Rank", "Employment Rank", "Education, Skills and Training Rank", "Health Deprivation and Disability Rank",
  "Crime Rank", "Barriers to Housing and Services Rank", "Living Environment Rank"
)
for (i in seq_along(domains)) d[[paste0("domain", i)]] <- f7[[grep(paste0("^", domains[i]), names(f7))]]
d$aged60 <- f7[[grep("^Older population aged 60 and over", names(f7))]] / d$population
stopifnot(nrow(d) == 32844L, !anyNA(d))

d$hundredth <- ceiling(100 * d$imd_rank / nrow(d))
d$residual  <- d$value - d$expected

# ---- Functions ---------------------------------------------------------------

# Share (%) of the population-weighted variance of x that lies between groups,
# corrected for the share expected by chance with that many groups.
between <- function(x, g, w = d$population) {
  means  <- tapply(x * w, g, sum) / tapply(w, g, sum)
  within <- sum(w * (x - means[as.character(g)])^2)
  total  <- sum(w * (x - sum(x * w) / sum(w))^2)
  n <- length(x)
  k <- length(means)
  100 * (1 - (within / (n - k)) / (total / (n - 1)))
}

lad_mean <- function(x) tapply(x * d$population, d$lad_code, sum) / tapply(d$population, d$lad_code, sum)

lads <- st_read(boundary_file, quiet = TRUE)
lads <- lads[order(lads$lad19cd), ]
stopifnot(identical(lads$lad19cd, names(lad_mean(d$value))))
lad_sha <- d$sha[match(lads$lad19cd, d$lad_code)]
xy <- st_coordinates(suppressWarnings(st_centroid(st_geometry(lads))))
gaps <- as.matrix(dist(xy))
diag(gaps) <- Inf

# Neighbours: each district's k nearest, or the districts it touches (islands
# take their nearest). Rows sum to one.
nearest <- function(k, keep = rep(TRUE, nrow(gaps))) {
  g <- gaps[keep, keep]
  t(apply(g, 1, function(x) (rank(x, ties.method = "first") <= k) / k))
}
touching <- st_touches(lads, sparse = FALSE) * 1
alone <- which(rowSums(touching) == 0)
touching[cbind(alone, apply(gaps[alone, , drop = FALSE], 1, which.min))] <- 1
touching <- touching / rowSums(touching)

moran <- function(x, w) {
  z <- as.numeric(x - mean(x))
  length(z) / sum(w) * sum(z * as.numeric(w %*% z)) / sum(z^2)
}
moran_test <- function(x, w, runs = 9999) {
  observed <- moran(x, w)
  shuffled <- replicate(runs, moran(sample(x), w))
  c(I = observed, p = (1 + sum(shuffled >= observed)) / (runs + 1))
}
p_text <- function(p) if (p < 0.00015) "p = 0.0001 (the smallest possible)" else sprintf("p = %.4f", p)

# ---- Tests -------------------------------------------------------------------

set.seed(2019)
out <- character()
say <- function(...) out <<- c(out, sprintf(...))

say("Digital poverty beyond deprivation: England, 32,844 LSOAs, 317 districts, 10 former SHAs")
say("Digital poverty score: low band 0, medium 50, high 100; population-weighted throughout")
say("")
say("1. Variation between LSOAs (chance-corrected share of variance)")
say("   IMD rank, in hundredths:                         %5.1f%% of all variation", between(d$value, d$hundredth))
say("   District, before adjustment for IMD:             %5.1f%% of all variation", between(d$value, d$lad_code))
say("   Region (SHA), before adjustment for IMD:         %5.1f%% of all variation", between(d$value, d$sha))
say("   District, after adjustment for IMD:              %5.1f%% of the variation left", between(d$residual, d$lad_code))
say("   Region (SHA), after adjustment for IMD:          %5.1f%% of the variation left", between(d$residual, d$sha))
out_l <- d$sha != "London"
say("   Region outside London, after adjustment:         %5.1f%% of the variation left", between(d$residual[out_l], d$sha[out_l], d$population[out_l]))
say("")

raw  <- lad_mean(d$value)
diff <- lad_mean(d$residual)
by_stratum <- split(seq_len(nrow(d)), d$hundredth)
chance_sd <- replicate(999, {
  x <- numeric(nrow(d))
  for (i in by_stratum) x[i] <- d$residual[i[sample.int(length(i))]]
  sd(lad_mean(x))
})
outside <- lad_sha != "London"
say("2. District differences from the score expected from IMD")
say("   Standard deviation across districts: %.1f points", sd(diff))
say("   If LSOAs of like IMD were shuffled between districts: %.1f points (largest of 999 shuffles %.1f), p = 0.001", mean(chance_sd), max(chance_sd))
stopifnot(sd(diff) > max(chance_sd))
tests <- list(
  "score before adjustment, 5 nearest districts"          = list(raw, nearest(5)),
  "difference from expected, 5 nearest districts"         = list(diff, nearest(5)),
  "difference from expected, touching districts"          = list(diff, touching),
  "difference from expected, 5 nearest, outside London"   = list(diff[outside], nearest(5, outside))
)
say("   Moran's I (0 = no clustering on the map, 1 = complete), 9,999 permutations:")
for (n in names(tests)) {
  m <- moran_test(tests[[n]][[1]], tests[[n]][[2]])
  say("     %-54s %.2f  %s", n, m[["I"]], p_text(m[["p"]]))
}
# Are regions more different than sets of districts drawn at random would be?
region_share <- function(x, w, g) {
  means <- tapply(x * w, g, sum) / tapply(w, g, sum)
  100 * sum(w * (means[g] - wmean(x, w))^2) / sum(w * (x - wmean(x, w))^2)
}
lad_pop <- as.numeric(tapply(d$population, d$lad_code, sum))
say("   Share of the district differences that lies between regions, 9,999 shuffles of districts between regions:")
for (n in c("all ten regions", "nine regions outside London")) {
  keep <- if (n == "all ten regions") rep(TRUE, length(diff)) else outside
  x <- as.numeric(diff)[keep]
  w <- lad_pop[keep]
  g <- lad_sha[keep]
  observed <- region_share(x, w, g)
  shuffled <- replicate(9999, region_share(x, w, sample(g)))
  say("     %-54s %.0f%%  (by chance %.0f%%)  %s", n, observed, mean(shuffled), p_text((1 + sum(shuffled >= observed)) / 10000))
}
say("")

# Regional differences and clustering under another value or adjustment.
regional <- function(x) tapply(x * d$population, d$sha, sum) / tapply(d$population, d$sha, sum)
north <- c("North East", "North West", "Yorkshire and the Humber", "East Midlands", "West Midlands")
summarise <- function(label, residual) {
  x <- lad_mean(residual)
  r <- regional(residual)
  others <- r[names(r) != "London"]
  gap <- function(keep) wmean(residual[keep], d$population[keep])
  say(
    "   %-44s %7.2f %7.1f %7.2f %8.1f %15s %15s %7.1f", label, cor(x, diff), sd(x), moran(x, nearest(5)), r[["London"]],
    sprintf("%.1f to %.1f", min(others), max(others)), names(others)[which.max(others)],
    gap(d$sha %in% north) - gap(!d$sha %in% north & out_l)
  )
}
header <- sprintf(
  "   %-44s %7s %7s %7s %8s %15s %15s %7s", "", "r", "SD", "Moran", "London", "other regions", "highest", "N - S"
)
say("   Columns below: correlation of district differences with the main analysis; their standard deviation; Moran's I;")
say("   London's difference from expected; range over the other nine regions; the highest region; five northern regions")
say("   minus the four southern regions outside London. Points of score, except r and Moran's I.")
say("")
say("3. Other placements of the IUC groups")
out <- c(out, header)
summarise("Main analysis", d$residual)
replace_value <- function(values) {
  x <- d
  for (g in names(values)) x$value[as.character(x$group) == g] <- values[[g]]
  x$value - expected_within(x, x$hundredth)
}
summarise("Youthful Urban Fringe to low", replace_value(list("Youthful Urban Fringe" = 0)))
summarise("Youthful Urban Fringe to high", replace_value(list("Youthful Urban Fringe" = 100)))
summarise("e-Rational Utilitarians to low", replace_value(list("e-Rational Utilitarians" = 0)))
summarise("e-Rational Utilitarians to high", replace_value(list("e-Rational Utilitarians" = 100)))
summarise("Digital Seniors to high", replace_value(list("Digital Seniors" = 100)))
high_only <- d
high_only$value <- 100 * (d$band == "High")
summarise("High band only (share of residents, %)", high_only$value - expected_within(high_only, high_only$hundredth))
low_only <- d
low_only$value <- 100 * (d$band != "Low")
summarise("Not in the low band (share of residents, %)", low_only$value - expected_within(low_only, low_only$hundredth))
say("")

say("4. Other adjustments (regression of LSOA values on smooth terms, population-weighted)")
fit <- function(terms) {
  lm(reformulate(terms, "value"), d, weights = population)
}
imd     <- "ns(imd_rank, 6)"
seven   <- sprintf("ns(domain%d, 5)", 1:7)
rural   <- "ruc"
age     <- "ns(aged60, 5)"
models <- list(
  "IMD rank"                                  = imd,
  "Education, skills and training domain only" = "ns(domain3, 6)",
  "Seven IMD domains, separately"             = seven,
  "IMD rank and rurality"                     = c(imd, rural),
  "IMD rank and share aged 60+"               = c(imd, age),
  "IMD rank, rurality and share aged 60+"     = c(imd, rural, age),
  "Seven domains, rurality and share aged 60+" = c(seven, rural, age)
)
fits <- lapply(models, fit)
out <- c(out, header)
for (n in names(fits)) summarise(n, d$value - fitted(fits[[n]]))
say("")
say("   Share of LSOA variation explained; then the share of the rest that lies between districts and between")
say("   regions, each followed in brackets by the same as a share of all LSOA variation:")
for (n in names(fits)) {
  res <- d$value - fitted(fits[[n]])
  r2  <- summary(fits[[n]])$adj.r.squared
  say(
    "   %-44s R2 %4.1f%%   districts %4.1f%% (%4.1f%%)   regions %4.1f%% (%3.1f%%)", n, 100 * r2,
    between(res, d$lad_code), (1 - r2) * between(res, d$lad_code), between(res, d$sha), (1 - r2) * between(res, d$sha)
  )
}
say("")
say("   Difference from expected by rurality (IMD hundredths, main analysis):")
by_ruc <- split(d, d$ruc)
for (n in names(by_ruc)) {
  x <- by_ruc[[n]]
  say("   %-50s %6d LSOAs %6.1f", n, nrow(x), wmean(x$residual, x$population))
}
say("")
say("   Region (SHA): difference from expected under each adjustment")
tab <- sapply(fits, function(f) regional(d$value - fitted(f)))
tab <- cbind(regional(d$residual), tab)
say("   %-26s %9s %9s %9s %9s %9s %9s %9s %9s", "", "main", "IMD", "educ", "domains", "+rural", "+age", "+both", "dom+both")
for (n in rownames(tab)[order(-tab[, 1])]) say("   %-26s %s", n, paste(sprintf("%9.1f", tab[n, ]), collapse = " "))

writeLines(out, "outputs/iuc_beyond_imd.txt")
cat(out, sep = "\n")
