# Digital poverty metrics for small areas

**What it does.** Describes digital poverty across the 32,844 Lower-layer Super Output Areas (LSOAs, 2011 boundaries) of England using the Internet User Classification (IUC) 2018, a geodemographic classification of how the residents of each small area use the Internet. The ten IUC groups are collapsed into three bands of low, medium and high digital poverty; the bands are tested against thirds and fifths of the Index of Multiple Deprivation (IMD) 2019 with Pearson chi-square tests; the diversity of IUC groups among each area’s LSOAs is mapped for England’s ten former Strategic Health Authorities (SHAs) and its 317 local authority districts; a digital poverty score is mapped for both before and after adjustment for IMD score; and the pattern left after adjustment is tested.

**Source.** Written for this repository in December 2026 by Iain Buchan; covered by the repository’s MIT licence. Nothing is imported from another repository. The input data are open and are fetched by the scripts on first run rather than held here (see Data).

## Scripts

| Script | Purpose |
|---|---|
| `iuc_data.R` | Shared helper, sourced by the other four. Defines the digital poverty bands and reads the IUC 2018 table and the IMD 2019 file (fetching each on first run), returning England’s LSOAs with their IUC group and band, and with their IMD score, rank, decile, population and district. Also holds the diversity indices, the digital poverty score with its adjustment for IMD score, and `arcgis_rows()`, which pages through an ArcGIS REST table. |
| `iuc_by_imd.R` | Bar chart of the number of LSOAs in each IUC group, by band (`outputs/iuc_groups_england.svg`), and chi-square tests of band against thirds (3 × 3) and fifths (5 × 3) of IMD 2019 rank, each with Cramér’s V, adjusted residuals and a sensitivity check on band placement (`outputs/iuc_band_by_imd_tertile.txt`, `outputs/iuc_band_by_imd_quintile.txt`). |
| `iuc_by_sha.R` | For the ten former SHAs, after building the LSOA to SHA lookup: the diversity of IUC groups among each SHA’s LSOAs (`outputs/iuc_diversity_by_sha.csv`, mapped in `outputs/iuc_diversity_by_sha.svg`), and a digital poverty score before and after adjustment for IMD score (`outputs/iuc_score_by_sha.csv`, mapped in `outputs/iuc_score_by_sha.svg` and `outputs/iuc_score_by_sha_imd_adjusted.svg`). |
| `iuc_by_lad.R` | For the 317 local authority districts: the diversity of IUC groups among each district’s LSOAs (`outputs/iuc_diversity_by_lad.csv`, mapped in `outputs/iuc_diversity_by_lad.svg`), and a digital poverty score before and after adjustment for IMD score (`outputs/iuc_score_by_lad.csv`, summarised in `outputs/iuc_score_by_lad_summary.txt`, mapped in `outputs/iuc_score_by_lad.svg` and `outputs/iuc_score_by_lad_imd_adjusted.svg`). |
| `iuc_beyond_imd.R` | Tests whether the score has a geographical pattern beyond IMD: variance between districts and regions, clustering on the map (Moran’s I), other placements of the IUC groups, and adjustment for the seven IMD domains, rurality and age (`outputs/iuc_beyond_imd.txt`). Run it after the other three. |

The scripts can be run from any directory. The first three do not depend on each other; the last uses the boundaries and lookup that `iuc_by_lad.R` and `iuc_by_sha.R` fetch:

```
Rscript DigitalPovertyMetrics/iuc_by_imd.R
Rscript DigitalPovertyMetrics/iuc_by_sha.R
Rscript DigitalPovertyMetrics/iuc_by_lad.R
Rscript DigitalPovertyMetrics/iuc_beyond_imd.R
```

Each sets its working directory to this folder, sources `iuc_data.R`, downloads what it needs into `data/` and writes to `outputs/`. The first run of `iuc_by_sha.R` takes two to three minutes while it pages through two ONS lookups of England’s 171,372 output areas; later runs use the cached files.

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

The same test on fifths of IMD 2019 rank, a 5 × 3 table. The fifths are pairs of the published deciles, the usual IMD quintiles:

| IMD 2019 rank | Low | Medium | High | LSOAs |
|---|---:|---:|---:|---:|
| Most deprived fifth | 71 (1.1%) | 552 (8.4%) | 5,945 (90.5%) | 6,568 |
| Second fifth | 614 (9.3%) | 2,538 (38.6%) | 3,417 (52.0%) | 6,569 |
| Middle fifth | 1,102 (16.8%) | 4,244 (64.6%) | 1,223 (18.6%) | 6,569 |
| Fourth fifth | 1,713 (26.1%) | 4,356 (66.3%) | 500 (7.6%) | 6,569 |
| Least deprived fifth | 2,928 (44.6%) | 3,420 (52.1%) | 221 (3.4%) | 6,569 |

Pearson chi-square = 17,279.0 on 8 degrees of freedom, p < 2.2 × 10⁻¹⁶; Cramér’s V = 0.513. Both tables have three bands, so V is on the same scale in each, and the finer split of deprivation shows a slightly stronger association (0.513 against 0.486).

| IMD 2019 rank | Low | Medium | High |
|---|---:|---:|---:|
| Most deprived fifth | −42.2 | −68.4 | +107.0 |
| Second fifth | −23.4 | −13.4 | +33.6 |
| Middle fifth | −6.4 | +33.8 | −30.1 |
| Fourth fifth | +14.9 | +36.9 | −51.1 |
| Least deprived fifth | +57.1 | +11.0 | −59.2 |

The gradient is steepest at the deprived end: the high band holds 90% of LSOAs in the most deprived fifth, 52% in the second and 19% in the middle fifth, falling to 3% in the least deprived.

Sensitivity to the bands: repeating the test on thirds with one arguable group moved gives Cramér’s V between 0.34 and 0.53 (below); on fifths it gives 0.38 to 0.56 (`outputs/iuc_band_by_imd_quintile.txt`).

| One group moved (thirds) | Chi-square | Cramér’s V |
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

### Digital poverty score by region

![Map of the digital poverty score of each of England’s ten former Strategic Health Authorities](outputs/iuc_score_by_sha.svg)

![Map of the digital poverty score of each of England’s ten former Strategic Health Authorities after adjustment for IMD 2019 score](outputs/iuc_score_by_sha_imd_adjusted.svg)

The score and its adjustment for IMD score are those defined for districts below, applied to the ten former SHAs. The two maps share one colour scale. `outputs/iuc_score_by_sha.csv` also gives the share of residents in each band.

| Region (former SHA) | IMD score | Score | Expected from IMD | Difference | Adjusted score |
|---|---:|---:|---:|---:|---:|
| North East | 28.0 | 73.1 | 65.7 | +7.4 | 63.9 |
| North West | 28.1 | 65.1 | 64.9 | +0.2 | 56.8 |
| Yorkshire and the Humber | 26.0 | 66.4 | 62.2 | +4.2 | 60.8 |
| East Midlands | 20.4 | 61.1 | 54.7 | +6.4 | 62.9 |
| West Midlands | 25.3 | 66.6 | 62.4 | +4.2 | 60.7 |
| East of England | 17.4 | 53.9 | 49.8 | +4.1 | 60.6 |
| London | 21.8 | 44.0 | 59.1 | −15.1 | 41.4 |
| South East Coast | 16.6 | 48.6 | 48.1 | +0.5 | 57.0 |
| South Central | 14.4 | 41.0 | 44.4 | −3.3 | 53.2 |
| South West | 18.2 | 55.0 | 51.2 | +3.8 | 60.3 |
| England | 21.7 | 56.5 | 56.5 | 0.0 | 56.5 |

After adjustment London stands apart, 15.1 points below the score expected from its deprivation, and South Central is the only other region below expectation. The North East and the East Midlands are furthest above it. The north–south gap mostly goes with deprivation once London is set aside: the five northern regions together score 15.5 points above the four southern regions outside London before adjustment and 2.2 points above them after it (17.4 and 7.2 points with London included in the south). The North West, which has the highest IMD score of the ten, scores almost exactly as expected, and the East of England and the South West have adjusted scores close to those of Yorkshire and the Humber and the West Midlands.

### Diversity of IUC groups by district

![Map of the effective number of IUC 2018 groups among the LSOAs of each of England’s 317 local authority districts](outputs/iuc_diversity_by_lad.svg)

The same measure for England’s 317 local authority districts (2019 boundaries). `outputs/iuc_diversity_by_lad.csv` has the same columns as the regional table.

A district’s LSOAs are much less mixed than a region’s. The median district has an effective 5.1 groups (interquartile range 4.3 to 5.8) against 8.3 for England as a whole, and only Canterbury (8.8) and Leeds (8.3) exceed the national figure. After them the widest mixes are in Lancaster (8.2), York (8.2), Bournemouth, Christchurch and Poole (8.1) and Sheffield (8.1). The narrowest are in districts dominated by a single group, at either end of the digital poverty scale: e-Veterans are 75% of Elmbridge’s LSOAs (2.2) and 72% of Wokingham’s (2.7), and Passive and Uncommitted Users are 74% of Barking and Dagenham’s (2.3) and 65% of Harlow’s (2.5).

Size matters to this measure. A district with few LSOAs cannot show a wide mix: the Isles of Scilly are a single LSOA, so their diversity is 1 by definition, and the City of London has six. Across districts the effective number of groups rises with the number of LSOAs (correlation 0.31), so small and large districts are not compared on equal terms.

### Digital poverty score by district

![Map of the digital poverty score of each of England’s 317 local authority districts](outputs/iuc_score_by_lad.svg)

![Map of the digital poverty score of each district after adjustment for IMD 2019 score](outputs/iuc_score_by_lad_imd_adjusted.svg)

**Score.** Each LSOA scores 0, 50 or 100 for the low, medium or high band, and a district’s score is the population-weighted mean of its LSOAs, using the mid-2015 populations in the IMD file (the weighting behind the published district IMD average score). A score of 0 means that every resident lives in a low band LSOA and 100 that every resident lives in a high band LSOA. England scores 56.5. District scores run from 9.6 (Richmond upon Thames) to 88.6 (Sandwell), with a median of 56.3.

**Adjustment for IMD score.** By indirect standardisation. Each LSOA’s expected value is the mean value of England’s LSOAs in the same hundredth of the IMD ranking, that is, of LSOAs with much the same IMD score. A district’s expected score is the population-weighted mean of its LSOAs’ expected values, and its adjusted score is England’s score plus the difference between its score and its expected score. The adjusted score therefore stays on the scale of the unadjusted one, and the two maps share one set of classes. It shows how much digital poverty a district has beyond what the deprivation of its neighbourhoods predicts.

Before adjustment the score follows deprivation: its correlation with the district IMD average score is 0.71. After adjustment the correlation is −0.04 and the spread of scores is narrower (standard deviation 17.4 before, 12.3 after); 191 of the 317 districts are within 10 points of their expected score.

| | Five highest | Five lowest |
|---|---|---|
| Score | Sandwell 88.6, Great Yarmouth 88.2, Barking and Dagenham 87.5, Blackpool 87.0, Tendring 86.4 | Richmond upon Thames 9.6, Wokingham 12.5, Wandsworth 13.4, Elmbridge 13.4, St Albans 15.0 |
| Adjusted score | East Devon 87.6, North Norfolk 85.5, Rother 81.5, North East Derbyshire 79.6, Arun 79.6 | Islington 14.2, Lambeth 16.0, Hammersmith and Fulham 17.1, Kensington and Chelsea 19.6, Wandsworth 20.9 |

The districts furthest above expectation are mostly rural or coastal ones of average or below-average deprivation where the Settled Offline Communities and Passive and Uncommitted Users groups are common. The districts furthest below are inner London boroughs, where e-Professionals and Youthful Urban Fringe dominate whatever the level of deprivation (Islington scores 27.9 against an expected 70.2), followed by Cambridge and by Brighton and Hove. Thirty of London’s 33 boroughs score below expectation, and across all 33 the mean difference is −15.9 points. Among the most deprived districts, Blackpool, Knowsley, Middlesbrough and Kingston upon Hull score within 5 points of expectation, while Liverpool (69.8 against 81.6) and Manchester (60.1 against 83.2) score well below it.

The adjustment depends little on how it is done. Standardising on deciles of the IMD ranking instead of hundredths gives differences from expectation that correlate 0.999 with those used here, and the residuals of a straight line of district score on district IMD average score (which explains half the variance between districts) correlate 0.985. The score itself correlates 0.998 with the unweighted mean of LSOA values and 0.91 with the share of residents in the high band. `outputs/iuc_score_by_lad_summary.txt` holds these figures and the ten highest and lowest districts before and after adjustment.

### Is there a geographical pattern beyond deprivation?

Beyond the overall IMD there is, and it is strong between districts. IMD rank accounts for 43% of the variation between LSOAs, and differences between districts for a further 12%. Districts differ from their expected score by 12.3 points (standard deviation), against 3.6 points if LSOAs of like IMD were shuffled between districts, and neighbouring districts differ in the same direction (Moran’s I 0.54; 0.26 outside London; both p = 0.0001). Between regions the pattern is mainly London against the rest: outside London, region accounts for 8% of the differences between districts, against 4% expected by chance (p = 0.04).

It is not good evidence of something separate from deprivation and demography, because most of it goes when the seven IMD domains are entered separately or the share of residents aged 60 and over is added:

| Adjusted for | Variation between LSOAs explained | Left between districts (% of all variation) | Left between regions (% of all variation) | Moran’s I of district differences | London, points from expected |
|---|---:|---:|---:|---:|---:|
| Overall IMD rank | 43.1% | 12.0% | 3.8% | 0.54 | −15.2 |
| IMD rank and rurality | 46.2% | 9.2% | 1.6% | 0.39 | −8.0 |
| IMD rank and share aged 60+ | 63.4% | 4.0% | 0.5% | 0.43 | −2.5 |
| Education, skills and training domain only | 52.1% | 5.4% | 1.3% | 0.40 | −1.0 |
| Seven IMD domains separately | 62.3% | 2.6% | 0.2% | 0.27 | −1.5 |
| Seven domains, rurality and share aged 60+ | 74.3% | 1.5% | 0.1% | 0.24 | +0.9 |

These adjustments are regressions on smooth terms, so the first row differs slightly from the standardised scores above. The pattern does not depend on the bands: moving each of the three arguable groups leaves London 6.9 to 23.4 points below expectation and Moran’s I at 0.41 or more. `outputs/iuc_beyond_imd.txt` has the full results.

## Data

All inputs are open data. The scripts fetch them on first run into `data/`, which is git-ignored (see the root `.gitignore`), in keeping with this repository’s practice of pointing to open data rather than copying it.

| Input | Used by | Source | Licence |
|---|---|---|---|
| Internet User Classification 2018, LSOA level | all | Alexiou A, Singleton A (2018), Consumer Data Research Centre (now the Geographic Data Service): https://data.geods.ac.uk/dataset/internet-user-classification | Open Government Licence v3 |
| English indices of deprivation 2019, File 7 (all ranks, deciles and scores, population denominators, and the 2019 district of each LSOA) | all | Ministry of Housing, Communities and Local Government: https://www.gov.uk/government/statistics/english-indices-of-deprivation-2019 | Open Government Licence v3 |
| Output area lookups, December 2011: output area to primary care organisation to SHA, and output area to LSOA | `iuc_by_sha.R` | ONS Open Geography Portal: https://geoportal.statistics.gov.uk (services `OA11_PCO11_SHA11_EW_LU` and `OA11_LSOA11_MSOA11_LAD11_EW_LUv2`) | Open Government Licence v3 |
| SHA boundaries, December 2005, generalised (service `SHA_DEC_2005_EN_BGC`) | `iuc_by_sha.R` | ONS Open Geography Portal | Open Government Licence v3 |
| Local authority district boundaries, December 2019, ultra generalised (service `Local_Authority_Districts_December_2019_UGCB_UK_2022`) | `iuc_by_lad.R` | ONS Open Geography Portal | Open Government Licence v3 |
| Rural-Urban Classification 2011 of LSOAs (layer `RUC11_LSOA11_EW`) | `iuc_beyond_imd.R` | ONS Open Geography Portal | Open Government Licence v3 |

**The IUC file.** The official download needs a free sign-in at the address above. Save it as `data/iuc2018.csv` and the scripts use it in preference. Without it they read the same table from a public copy on ArcGIS Online (item `3a88d79b810646c0928c9f5d980ec8f6`, published by a third party in May 2022, not by the classification’s authors) and cache it as `data/iuc2018_arcgis_public_copy.csv`. On 14 December 2026 that copy held 41,729 areas (32,844 in England, 1,909 in Wales, 6,976 in Scotland); it matched a second, separately published public copy in every area, and matched three local extracts published separately (Manchester, Hounslow and County Durham) in all 748 of their LSOAs. It has not been compared with the official file. `read_iuc_england()` stops if the table it reads does not hold each of England’s 32,844 LSOAs exactly once with a known group.

**Regions.** No direct LSOA to SHA lookup was found on the ONS portal, so the script joins the two output area lookups; every LSOA’s output areas fall in a single SHA, so the assignment is exact. The portal holds boundaries for the 28 SHAs of 2002 to 2006 but none were found for the ten that replaced them, so the map dissolves the 28 into the ten using the table in the script. Checked against the lookup, the dissolved regions agree with it for all 317 local authority districts (2019 boundaries).

**Districts.** The IMD file assigns each LSOA to one of the 317 local authority districts of 2019, the geography on which the indices were published. Later reorganisations (Buckinghamshire in 2020, Northamptonshire in 2021, and Cumbria, North Yorkshire and Somerset in 2023) are not applied. District boundaries are the ultra generalised set (500 m), and London’s boroughs are drawn a second time, enlarged, beside each map. Checked on 14 December 2026, the population-weighted district IMD scores computed here match the published district average scores (File 10 of the same release) to within 0.001 for all 317 districts.

**Attribution.** Alexiou, A. and Singleton, A. (2018). The 2018 Internet User Classification. GeoDS. Contains National Statistics data Crown copyright and database right (2017); contains Ofcom data (2016); contains GeoDS data from data partners (2017). Indices of deprivation: contains public sector information licensed under the Open Government Licence v3.0. Lookups and boundaries: source Office for National Statistics, licensed under the Open Government Licence v3.0; contains OS data © Crown copyright and database right 2026.

## R packages

`ggplot2` (4.0 or later, for `facet_wrap(space = )`), `jsonlite`, `scales`, `sf`, `svglite`. Written and run with R 4.6.1, ggplot2 4.0.5, jsonlite 2.0.0, scales 1.4.0, sf 1.1.4 and svglite 2.3.0.

## Caveats

- **The bands are a judgement.** They are not part of the IUC. Eight groups are placed by an explicit statement of the level of use; two are not. The summary of Youthful Urban Fringe that could be read describes its residents (young, many students, at the edge of city centres) and not how much they use the Internet, and the 2018 user guide could not be obtained to check, so its medium placement is unverified. e-Rational Utilitarians combine high demand with poor infrastructure, and medium is a compromise between the two. Digital Seniors are described as making average use, hence medium, although the group is older than most. The sensitivity table shows what moving each of the three does; the placement of e-Rational Utilitarians matters most, because it is the second largest group.
- **Areas, not people.** The IUC classifies neighbourhoods by their typical resident. Nothing here describes individuals, and a household in a low band area can be digitally excluded.
- **Not independent evidence.** The IUC and the IMD are both built from area-level data on people and places and may share ingredients, so part of the association may be structural. Neighbouring LSOAs also resemble each other, which the chi-square test’s assumption of independent observations ignores; read the effect size, not the p-value.
- **Diversity is not poverty.** The effective number of groups measures how mixed an area’s LSOAs are, counting each LSOA once whatever its population. London and the North East are both narrow, for opposite reasons. The band shares beside it say which way an area leans.
- **The score is a construct.** It is not part of the IUC. It inherits every judgement in the bands and adds another, that the medium band sits halfway between low and high. It summarises neighbourhood types, and is not a measured rate of digital exclusion.
- **Adjusted is not explained.** The adjusted score removes the part of an area’s score that goes with the deprivation of its LSOAs. It does not say why the remainder differs, and because the IUC and the IMD may share ingredients, some of what is removed may be structural.
- **Small districts.** Scores and diversity rest on few LSOAs in the smallest districts (one in the Isles of Scilly, six in the City of London, 23 in Rutland), and are correspondingly unstable there.
- **Vintage.** The IUC was published in 2018 from data of the preceding years, the IMD is the 2019 edition with mid-2015 populations, LSOAs are the 2011 set, districts are those of 2019 and the SHAs were abolished in 2013.

## References

- Singleton A, Alexiou A, Savani R. Mapping the geodemographics of digital inequality in Great Britain: an integration of machine learning into small area estimation. *Computers, Environment and Urban Systems* 2020;82:101486. https://doi.org/10.1016/j.compenvurbsys.2020.101486
- Kontopantelis E, Buchan I, Webb RT, Ashcroft DM, Mamas MA, Doran T. Disparities in mortality among 25–44-year-olds in England: a longitudinal, population-based study. *Lancet Public Health* 2018;3:e567–e575. https://doi.org/10.1016/S2468-2667(18)30177-4
