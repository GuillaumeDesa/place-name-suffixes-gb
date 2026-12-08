# Place-name suffixes in Great Britain

[![License: CC BY-NC 4.0](https://img.shields.io/badge/License-CC%20BY--NC%204.0-lightgrey.svg)](https://creativecommons.org/licenses/by-nc/4.0/)

An interactive [Shiny](https://shiny.posit.co/) app for exploring the geography of
place-name suffixes (*-ton*, *-by*, *-thorpe*, *-ford*, *-wick* …) in Great Britain,
built on [OS Open Names](https://osdatahub.os.uk/data/downloads/open/OpenNames).
It was designed for toponymic and dialectological research.

## Features

- **Choose one or more suffixes** from a list (`suffixes.txt`) or type your own.
  Variants such as `burg/burgh/borough/boro/bury` are treated as one group.
- **Coloured dots** for each suffix on a map of Great Britain, with popups
  (name, second name, settlement type, postcode district).
- **Kernel density estimation (KDE)** per suffix, with adjustable bandwidth.
- **Relative density**: KDE of the suffix divided by the KDE of all place names,
  so the map shows where the suffix is *over-represented*, not just where people live.
- **A vs B comparison**: log2 ratio of the densities of two suffixes
  (e.g. *-by* vs *-ham*).
- **Postcode specificity**:
  - a table per postcode area (e.g. `DL`) or district (e.g. `DL10`) with counts,
    share, location quotient (LQ) and a binomial test (Benjamini-Hochberg adjusted);
  - a map layer shading postcode areas by LQ.
- **Matching options**: end of the full name or of any word; match on NAME1, NAME2 or
  both (useful for bilingual Welsh/English names); *compounds only* (drops names that
  consist of the suffix alone, such as *Wick*).
- **Discover suffixes** tab: the most frequent word-final letter strings in the data,
  with their geographic concentration, to help extend the suffix list.
- **CSV export** of all matches (with British National Grid and WGS84 coordinates).
- Choice of basemaps that need no API key, plus a coastline outline.

## Requirements

- R (>= 4.1 recommended, for the `|>` pipe)
- Packages: `shiny`, `leaflet`, `data.table`, `sf`, `MASS`, `terra`, `DT`,
  `rnaturalearth`, `rnaturalearthdata`

```r
source("install_packages.R")
```

## Getting the data

1. Download **OS Open Names (CSV)** from
   <https://osdatahub.os.uk/data/downloads/open/OpenNames> (free, no licence fee).
2. Unzip it into a folder called `OS_Open_Names/` next to `app.R`
   (the folder must contain `DATA/`, `DOC/` and `README.TXT`).
   If you unzip elsewhere, change `DATA_DIR` at the top of `app.R`.

The data are not included in this repository.

## Running the app

```r
shiny::runApp()
```

On the first launch the app reads the ~800 CSV files, keeps the populated places,
builds approximate postcode boundaries, and saves two caches (`places.rds`,
`boundaries.rds`). This takes a few minutes; later launches take seconds.
Delete the two `.rds` files to force a rebuild (e.g. after downloading a new
OS Open Names release).

## The suffix list

`suffixes.txt` has one suffix per line; `/` separates spelling variants that
should be counted together. `suffixes_extra.txt` contains suggested additions
to review. To use them, append them to `suffixes.txt` (or point `SUFFIX_FILE`
in `app.R` to a file of your own). The *Discover suffixes* tab can suggest
further candidates from the data.

Suggested sources for building a more complete list: Mills, *A Dictionary of
British Place-Names*; Watts, *Cambridge Dictionary of English Place-Names*;
the English Place-Name Society survey; the Key to English Place-Names database
(<https://kepn.nottingham.ac.uk>); Watson, *Celtic Place-Names of Scotland*;
Hywel Wyn Owen, *Place-Names of Wales*.

## Methodological notes

- **Matching is orthographic, not etymological.** A name ending in *-ham* may
  derive from OE *hām* or *hamm*; *-ing* can be a suffix or part of a stem.
  Check the matches (popups or CSV) before drawing conclusions.
- **KDE** uses a Gaussian kernel on British National Grid coordinates; the slider
  sets the kernel's standard deviation in km. Results depend on this choice.
- **Relative density and A/B maps** mask sparsely settled areas, where ratios are
  unstable. Both are ratios of densities: a strong signal in a thin area may rest on
  very few names.
- **Postcode boundaries are approximate.** OS Open Names contains postcode points,
  not polygons. The app computes Voronoi cells around the centre of each postcode
  district's points and clips them to the coastline (Natural Earth, 1:50m). Do not
  treat them as official boundaries.
- Postcode areas are administrative units, not dialect areas; LQ values for areas
  with few names are unstable (hence the minimum-count filter).
- Bilingual places in Wales may store one name in `NAME1` and the other in `NAME2`;
  by default both are searched.

## Data and licences

- **Code, documentation and suffix lists**: [CC BY-NC 4.0](https://creativecommons.org/licenses/by-nc/4.0/): free to share and adapt with attribution, for non-commercial purposes (see `LICENSE`).
- **OS Open Names**: Contains OS data © Crown copyright and database right.
  Used under the [Open Government Licence](https://www.ordnancesurvey.co.uk/documents/licences/os-open-data-licence.pdf)
  terms supplied with the data (`DOC/LICENCE.TXT`). Not redistributed here.
- **Coastline**: [Natural Earth](https://www.naturalearthdata.com/) (public domain).
- **Map tiles**: © OpenStreetMap contributors; Esri World Gray Canvas / World
  Topographic Map. Please respect the tile providers' usage policies; OpenStreetMap's
  public tile servers are intended for light use only.

## Citation

If you use this app in published work, please cite OS Open Names and this
repository (Desagulier, 2026 and [https://github.com/GuillaumeDesa/place-name-suffixes-gb](https://github.com/GuillaumeDesa/place-name-suffixes-gb)).
