# Data dictionary

Studies 1 to 5 are simulated by the scripts in `data-raw/` (run
`source("data-raw/make-all.R")` from the project folder to rebuild them).
They illustrate hypothetical mechanisms and are **not** evidence about any
real species, site or chemical. Study 6 is real: the mesocosm experiment
with the fungicide azoxystrobin of Amador P, Vega C, Navarro Pacheco NI,
Moratalla-López J, Palacios J, Crettaz Minaglia MC, López I, Díaz M, Rico A
(2024), *Aquatic Toxicology* 267, 106828,
<https://doi.org/10.1016/j.aquatox.2023.106828>, licensed CC BY 4.0 (cite the
article if you use the data). `data-raw/mesocosm.R` prepares its files from
the raw data distributed with the R package bmassa. Missing values are
written `NA`.

## plants.csv — Study 1, plants in the field (135 rows, one per plant)

| Column | Meaning | Unit / values |
|---|---|---|
| plant_id | Plant code (key) | P001–P135 |
| site | Site | S01–S09 (15 plants each) |
| habitat | Habitat of the site | grassland, shrubland, woodland_edge (3 sites each) |
| light | Canopy openness above the plant | % (0–100) |
| height | Plant height | cm |
| flowering | Plant flowering at the survey | 0 = no, 1 = yes |

## vegetation.csv — Study 2, vegetation in plots (80 rows, one per plot)

| Column | Meaning | Unit / values |
|---|---|---|
| plot_id | Plot code (key) | V01-1 … V10-8 |
| site | Site | V01–V10 (8 plots each) |
| grazing | Grazing treatment of the plot | grazed (plots 1–4), fenced (plots 5–8) |
| area | Area surveyed | m² (1, 2 or 4) |
| nitrogen | Soil total nitrogen | mg/kg |
| phosphorus | Soil available phosphorus | mg/kg |
| cover | Total vegetation cover | % |
| stems | Stems of the focal forb in the surveyed area | count |

## growth.csv — Study 3, growth in the laboratory (48 rows, one per snail)

| Column | Meaning | Unit / values |
|---|---|---|
| snail_id | Snail code (key) | G01–G48 |
| block | Incubator | B1–B4 (12 snails each) |
| temperature | Temperature treatment | °C (15, 20, 25) |
| food | Food treatment | low, high |
| initial_length | Shell length at the start | mm |
| growth | Shell growth in 21 days | mm |

## mortality.csv — Study 4, mortality test (30 rows, one per beaker)

| Column | Meaning | Unit / values |
|---|---|---|
| beaker | Beaker code (key) | M01–M30 |
| batch | Batch (culture) of the organisms | L1–L5 (one beaker per concentration) |
| concentration | Nominal concentration | mg/L (0, 2, 4, 6, 8, 10) |
| exposed | Organisms placed in the beaker | count (9 or 10) |
| dead | Organisms dead after 96 h | count |
| alive | Organisms alive after 96 h | count (dead + alive = exposed) |

## reproduction.csv — Study 5, reproduction test (127 rows, one per brood)

| Column | Meaning | Unit / values |
|---|---|---|
| female | Female code | F01–F50 (10 per concentration) |
| lot | Lot of origin of the female | A, B |
| concentration | Nominal concentration | µg/L (0, 1, 2, 4, 8) |
| initial_length | Body length at the start | mm |
| brood | Brood number | 1–3 (absent rows: the female died before) |
| offspring | Offspring in the brood | count |

Key: female + brood.

## mesocosm_tanks.csv — Study 6, mesocosms (24 rows, one per mesocosm)

| Column | Meaning | Unit / values |
|---|---|---|
| tank | Mesocosm code (key): habitat, concentration, replicate | L-0-1 … S-200-3 |
| habitat | Origin of the community | lake (eutrophic lake), spring (water spring) |
| concentration | Nominal concentration of azoxystrobin (applied on days 0 and 14) | µg/L (0, 2, 20, 200) |
| replicate | Replicate within habitat and concentration | 1–3 |
| volume_l | Volume of water | L |

## mesocosm_plankton.csv — Study 6, plankton (120 rows, one per mesocosm and date)

| Column | Meaning | Unit / values |
|---|---|---|
| tank | Mesocosm code | L-0-1 … S-200-3 |
| day | Day relative to the first application | −7, 7, 21, 35, 56 |
| phytoplankton | Total phytoplankton | cells/mL |
| zooplankton | Total zooplankton | individuals/L |

Key: tank + day. Every sample taken has a row: this table is the list of samples.

## mesocosm_abundance.csv — Study 6, macroinvertebrates (239 rows, one per mesocosm, date and taxon found)

| Column | Meaning | Unit / values |
|---|---|---|
| tank | Mesocosm code | L-0-1 … S-200-3 |
| day | Day relative to the first application | −7, 7, 21, 35, 56 |
| taxon | Macroinvertebrate taxon | Micronecta scholtzi, Chironomidae (larvae), Echinogammarus |
| count | Individuals caught in the two traps of the mesocosm | count |

Key: tank + day + taxon. Only taxa that were found are recorded: a missing
combination of mesocosm, date and taxon is a **zero**, not a lost sample
(no sample was lost).

## survey_s01.csv — the ten plants of Chapters 2–5

Written by Chapter 5: plant, habitat, light (%), height (cm), flowering
(TRUE/FALSE), height_m (m), site.
