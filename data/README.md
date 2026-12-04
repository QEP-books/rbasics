# Data dictionary

All files are simulated by the scripts in `data-raw/` (run
`source("data-raw/make-all.R")` from the project folder to rebuild them).
They illustrate hypothetical mechanisms and are **not** evidence about any
real species, site or chemical. Missing values are written `NA`.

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

## mesocosm_tanks.csv — Study 6, tanks (16 rows, one per tank)

| Column | Meaning | Unit / values |
|---|---|---|
| tank | Tank code (key) | T01–T16 |
| position | Position in the 4 × 4 grid | A1–D4 |
| nutrients | Nutrient treatment | control, added |
| pesticide | Pesticide treatment (applied on day 0) | control, applied |
| volume_l | Volume of the tank | L |

## mesocosm_environment.csv — Study 6, conditions (96 rows, one per tank and date)

| Column | Meaning | Unit / values |
|---|---|---|
| tank | Tank code | T01–T16 |
| day | Day relative to the application | −7, 7, 14, 28, 42, 56 |
| temperature | Water temperature | °C |
| ph | pH | – |
| oxygen | Dissolved oxygen | mg/L |
| chlorophyll | Chlorophyll-a | µg/L (one sample lost: T12, day 42) |

Key: tank + day.

## mesocosm_abundance.csv — Study 6, zooplankton (287 rows, one per tank, date and taxon)

| Column | Meaning | Unit / values |
|---|---|---|
| tank | Tank code | T01–T16 |
| day | Day relative to the application | −7, 7, 14, 28, 42, 56 |
| taxon | Zooplankton group | Daphnia, Copepoda, Rotifera |
| count | Individuals in a 2-L sample | count |

Key: tank + day + taxon. The Daphnia sample of T07 on day 28 was lost (the row
is absent, not zero).

