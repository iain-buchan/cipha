# Digital poverty metrics for small areas

**What it does.** Describes digital poverty across the 32,844 Lower-layer Super Output Areas (LSOAs, 2011 boundaries) of England using the Internet User Classification (IUC) 2018, a geodemographic classification of how the residents of each small area use the Internet. The ten IUC groups are collapsed into three bands of low, medium and high digital poverty; the bands are tested against thirds of the Index of Multiple Deprivation (IMD) 2019 with a 3 × 3 Pearson chi-square test; and the diversity of IUC groups among each region’s LSOAs is mapped for England’s ten former Strategic Health Authorities (SHAs).

**Source.** Written for this repository in December 2026 by Iain Buchan; covered by the repository’s MIT licence. Nothing is imported from another repository. The input data are open and are fetched by the scripts on first run rather than held here (see Data).

## Scripts

| Script | Purpose |
|---|---|
| `iuc_data.R` | Shared helper, sourced by the other two. Defines the digital poverty bands, reads the IUC 2018 table (fetching it on first run) and returns England’s LSOAs with their IUC group and band. Also holds `arcgis_rows()`, which pages through an ArcGIS REST table. |
| `iuc_by_imd.R` | Bar chart of the number of LSOAs in each IUC group, by band (`outputs/iuc_groups_england.svg`), and the 3 × 3 chi-square test of band against IMD 2019 tertile with Cramér’s V, adjusted residuals and a sensitivity check on band placement (`outputs/iuc_band_by_imd_tertile.txt`). |
| `iuc_diversity_by_sha.R` | Builds the LSOA to SHA lookup, computes the diversity of IUC groups among each SHA’s LSOAs (`outputs/iuc_diversity_by_sha.csv`) and maps it (`outputs/iuc_diversity_by_sha.svg`). |

The two analysis scripts do not depend on each other and can be run in either order, from any directory:

```
Rscript DigitalPovertyMetrics/iuc_by_imd.R
Rscript DigitalPovertyMetrics/iuc_diversity_by_sha.R
```

Each sets its working directory to this folder, sources `iuc_data.R`, downloads what it needs into `data/` and writes to `outputs/`. The first run of `iuc_diversity_by_sha.R` takes two to three minutes while it pages through two ONS lookups of England’s 171,372 output areas; later runs use the cached files.

## Digital poverty bands

The IUC’s groups are categories, not a scale. The bands are this project’s grouping, made from the level of Internet use and access in each group’s published description, and are defined once in `iuc_data.R`.

| Band | IUC group | Level of use in the published description |
|---|---|---|
| Low | e-Cultural Creators | High engagement, with most residents online every day |
| Low | e-Professionals | High engagement by practised users, daily and in many settings |
| Low | e-Veterans | Regular, experienced users |
| Medium | Youthful Urban Fringe | Not stated in the summary available (see Caveats) |
| Medium | e-Rational Utilitarians | Demand is high, but rural and semi-rural infrastructure limits access |
| Medium | e-Mainstream | The typical (modal) pattern of use |
| Medium | Digital Seniors | Middling use, mainly on a home computer |
| High | Passive and Uncommitted Users | Many residents barely use the Internet, or not at all |
| High | Settled Offline Communities | Little engagement; access is occasional or absent |
| High | e-Withdrawn | The lowest engagement of the ten groups |

## Results

### LSOAs by IUC group and band

![Number of LSOAs in England in each of the ten IUC 2018 groups, in three bands of digital poverty](outputs/iuc_groups_england.svg)

Of England’s 32,844 LSOAs, 6,428 (19.6%) are in the low band, 15,110 (46.0%) in the medium band and 11,306 (34.4%) in the high band.

### Band by deprivation

Number of LSOAs (and share of the row) in each band, by third of IMD 2019 rank:

| IMD 2019 rank | Low | Medium | High | LSOAs |
|---|---:|---:|---:|---:|
| Most deprived third | 393 (3.6%) | 2,031 (18.6%) | 8,524 (77.9%) | 10,948 |
| Middle third | 1,869 (17.1%) | 6,813 (62.2%) | 2,266 (20.7%) | 10,948 |
| Least deprived third | 4,166 (38.1%) | 6,266 (57.2%) | 516 (4.7%) | 10,948 |

Pearson chi-square = 15,501.3 on 4 degrees of freedom, p < 2.2 × 10⁻¹⁶; Cramér’s V = 0.486. With this many areas almost any departure from independence is statistically significant, so the effect size is the figure to read: it is a strong association for a 3 × 3 table.

Adjusted (standardised) residuals show where the table departs from independence:

| IMD 2019 rank | Low | Medium | High |
|---|---:|---:|---:|
| Most deprived third | −51.6 | −70.6 | +117.2 |
| Middle third | −8.1 | +41.7 | −37.0 |
| Least deprived third | +59.7 | +28.9 | −80.1 |

High digital poverty is concentrated in the most deprived third (78% of its LSOAs, against 5% in the least deprived third), and low digital poverty in the least deprived third.

Sensitivity to the bands: repeating the test with one arguable group moved gives Cramér’s V between 0.34 and 0.53.

| One group moved | Chi-square | Cramér’s V |
|---|---:|---:|
| Youthful Urban Fringe to the low band | 14,882.0 | 0.476 |
| Youthful Urban Fringe to the high band | 17,307.4 | 0.513 |
| e-Rational Utilitarians to the low band | 18,485.6 | 0.530 |
| e-Rational Utilitarians to the high band | 7,584.5 | 0.340 |
| Digital Seniors to the high band | 10,999.3 | 0.409 |

### Diversity of IUC groups by region

![Map of the effective number of IUC 2018 groups among the LSOAs of each of England’s ten former Strategic Health Authorities](outputs/iuc_diversity_by_sha.svg)

Diversity is the effective number of IUC groups among a region’s LSOAs: the exponential of the Shannon entropy of the group shares (the Hill number of order 1). It runs from 1, when every LSOA is in the same group, to 10, when all ten groups are equally common. `outputs/iuc_diversity_by_sha.csv` also gives the Shannon and Gini–Simpson indices and each group’s share.

| Region (former SHA) | LSOAs | Effective number of IUC groups | Low band | Medium band | High band |
|---|---:|---:|---:|---:|---:|
| North East | 1,657 | 6.8 | 9.0% | 33.6% | 57.5% |
| North West | 4,497 | 7.3 | 12.3% | 43.9% | 43.8% |
| Yorkshire and the Humber | 3,317 | 7.6 | 12.3% | 40.8% | 46.8% |
| East Midlands | 2,774 | 7.8 | 13.7% | 48.1% | 38.2% |
| West Midlands | 3,487 | 7.1 | 11.3% | 44.0% | 44.7% |
| East of England | 3,614 | 7.4 | 19.5% | 51.4% | 29.1% |
| London | 4,835 | 6.1 | 36.4% | 39.9% | 23.7% |
| South East Coast | 2,773 | 7.2 | 24.3% | 52.7% | 23.0% |
| South Central | 2,609 | 6.8 | 33.2% | 49.7% | 17.1% |
| South West | 3,281 | 7.4 | 16.4% | 55.1% | 28.4% |
| England | 32,844 | 8.3 | 19.6% | 46.0% | 34.4% |

Every region has a narrower mix than England as a whole (8.3). The East Midlands has the widest (7.8) and London the narrowest (6.1): five groups cover 94% of London’s LSOAs, and the rural and older groups are almost absent there. Diversity does not follow a north–south line, but the composition does. The high band holds 38% to 58% of LSOAs in the five northern regions (North East, North West, Yorkshire and the Humber, East Midlands, West Midlands) and 17% to 29% in the five southern ones; the e-Withdrawn group alone holds 9% to 19% of LSOAs in the north and 2% to 4% in the south.

The regions are the ten SHAs of 2006 to 2013. They match the ten regions of Kontopantelis et al. (2018), whose north and south are the two sets of five above; that paper’s South East is the South East Coast SHA.

## Data

All inputs are open data. The scripts fetch them on first run into `data/`, which is git-ignored (see the root `.gitignore`), in keeping with this repository’s practice of pointing to open data rather than copying it.

| Input | Used by | Source | Licence |
|---|---|---|---|
| Internet User Classification 2018, LSOA level | both | Alexiou A, Singleton A (2018), Consumer Data Research Centre (now the Geographic Data Service): https://data.geods.ac.uk/dataset/internet-user-classification | Open Government Licence v3 |
| English indices of deprivation 2019, File 7 (all ranks, deciles and scores) | `iuc_by_imd.R` | Ministry of Housing, Communities and Local Government: https://www.gov.uk/government/statistics/english-indices-of-deprivation-2019 | Open Government Licence v3 |
| Output area lookups, December 2011: output area to primary care organisation to SHA, and output area to LSOA | `iuc_diversity_by_sha.R` | ONS Open Geography Portal: https://geoportal.statistics.gov.uk (services `OA11_PCO11_SHA11_EW_LU` and `OA11_LSOA11_MSOA11_LAD11_EW_LUv2`) | Open Government Licence v3 |
| SHA boundaries, December 2005, generalised (service `SHA_DEC_2005_EN_BGC`) | `iuc_diversity_by_sha.R` | ONS Open Geography Portal | Open Government Licence v3 |

**The IUC file.** The official download needs a free sign-in at the address above. Save it as `data/iuc2018.csv` and the scripts use it in preference. Without it they read the same table from a public copy on ArcGIS Online (item `3a88d79b810646c0928c9f5d980ec8f6`, published by a third party in May 2022, not by the classification’s authors) and cache it as `data/iuc2018_arcgis_public_copy.csv`. On 14 December 2026 that copy held 41,729 areas (32,844 in England, 1,909 in Wales, 6,976 in Scotland); it matched a second, separately published public copy in every area, and matched three local extracts published separately (Manchester, Hounslow and County Durham) in all 748 of their LSOAs. It has not been compared with the official file. `read_iuc_england()` stops if the table it reads does not hold each of England’s 32,844 LSOAs exactly once with a known group.

**Regions.** No direct LSOA to SHA lookup was found on the ONS portal, so the script joins the two output area lookups; every LSOA’s output areas fall in a single SHA, so the assignment is exact. The portal holds boundaries for the 28 SHAs of 2002 to 2006 but none were found for the ten that replaced them, so the map dissolves the 28 into the ten using the table in the script. Checked against the lookup, the dissolved regions agree with it for all 317 local authority districts (2019 boundaries).

**Attribution.** Alexiou, A. and Singleton, A. (2018). The 2018 Internet User Classification. GeoDS. Contains National Statistics data Crown copyright and database right (2017); contains Ofcom data (2016); contains GeoDS data from data partners (2017). Indices of deprivation: contains public sector information licensed under the Open Government Licence v3.0. Lookups and boundaries: source Office for National Statistics, licensed under the Open Government Licence v3.0; contains OS data © Crown copyright and database right 2026.

## R packages

`ggplot2` (4.0 or later, for `facet_wrap(space = )`), `jsonlite`, `scales`, `sf`, `svglite`. Written and run with R 4.6.1, ggplot2 4.0.5, jsonlite 2.0.0, scales 1.4.0, sf 1.1.4 and svglite 2.3.0.

## Caveats

- **The bands are a judgement.** They are not part of the IUC. Eight groups are placed by an explicit statement of the level of use; two are not. The summary of Youthful Urban Fringe that could be read describes its residents (young, many students, at the edge of city centres) and not how much they use the Internet, and the 2018 user guide could not be obtained to check, so its medium placement is unverified. e-Rational Utilitarians combine high demand with poor infrastructure, and medium is a compromise between the two. Digital Seniors are described as making average use, hence medium, although the group is older than most. The sensitivity table shows what moving each of the three does; the placement of e-Rational Utilitarians matters most, because it is the second largest group.
- **Areas, not people.** The IUC classifies neighbourhoods by their typical resident. Nothing here describes individuals, and a household in a low band area can be digitally excluded.
- **Not independent evidence.** The IUC and the IMD are both built from area-level data on people and places and may share ingredients, so part of the association may be structural. Neighbouring LSOAs also resemble each other, which the chi-square test’s assumption of independent observations ignores; read the effect size, not the p-value.
- **Diversity is not poverty.** The effective number of groups measures how mixed a region’s areas are, counting each LSOA once whatever its population. London and the North East are both narrow, for opposite reasons. The band shares beside it say which way a region leans.
- **Vintage.** The IUC was published in 2018 from data of the preceding years, the IMD is the 2019 edition, LSOAs are the 2011 set and the SHAs were abolished in 2013.

## References

- Singleton A, Alexiou A, Savani R. Mapping the geodemographics of digital inequality in Great Britain: an integration of machine learning into small area estimation. *Computers, Environment and Urban Systems* 2020;82:101486. https://doi.org/10.1016/j.compenvurbsys.2020.101486
- Kontopantelis E, Buchan I, Webb RT, Ashcroft DM, Mamas MA, Doran T. Disparities in mortality among 25–44-year-olds in England: a longitudinal, population-based study. *Lancet Public Health* 2018;3:e567–e575. https://doi.org/10.1016/S2468-2667(18)30177-4
