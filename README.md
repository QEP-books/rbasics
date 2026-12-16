# R Basics for Quantitative Ecology: companion materials

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25289097.svg)](https://doi.org/10.5281/zenodo.25289097)

Code, data and solutions of the book *R Basics for Quantitative Ecology:
Create, Explore and Model Your Own Data*, by
Pablo Amador (collection *Quantitative Ecology in
Practice*).

## Getting started

You need R (<https://cran.r-project.org>) and RStudio
(<https://posit.co/download/rstudio-desktop/>). Then, in the RStudio
console:

```r
install.packages("usethis")
usethis::use_course("QEP-books/rbasics")
```

R proposes a folder (usually your Desktop) and asks whether to proceed.
Read the options before typing a number: usethis shuffles the answers and
their wording every time, on purpose. To choose the folder yourself, use
`usethis::use_course("QEP-books/rbasics", destdir = "~/Documents")`. R then
downloads the project and opens it in RStudio. If you prefer, download the ZIP file from the green *Code* button of
this page, unzip it and double-click `rbasics.Rproj`.

A new RStudio window opens on the project, with the editor still empty.
The project name, **rbasics**, appears at the top right, and the **Files**
pane (bottom right) lists the folders `chapters`, `data`, `solutions`...
Click on `chapters` and then on a script to open it.

Install the packages of the book once:

```r
source("install.R")
```

Always open the project (`rbasics.Rproj`) before working: all
paths in the code are relative to this folder.

## What is here

| Folder | Contents |
|---|---|
| `chapters/` | The code of each chapter (`01-starting.R` … `16-ai.R`), in the order of the book |
| `solutions/` | Solutions to the exercises of each chapter |
| `data-raw/` | The scripts that create the data of the six studies |
| `data/` | The data files they produce, and their dictionary (`data/README.md`) |
| `R/_common.R` | Shared settings: colours, theme and table printing |
| `install.R` | Installs the packages used in the book |

## How to use the code

Read the book with the chapter script open, and run the code line by line
(*Ctrl + Enter*, or *Cmd + Enter* on a Mac). Better still, type it yourself
and use the script to check. A few lines stop with an error on purpose, to
show what an error looks like; they are marked in the scripts.

Chapter 5 rebuilds the files in `data/` from the scripts in `data-raw/`:

```r
source("data-raw/make-all.R")
```

The simulations use fixed seeds, so the files are identical on every
computer. The data of studies 1 to 5 are simulated: they illustrate
hypothetical mechanisms and are not evidence about any real species, site
or chemical.

Study 6 is real: the mesocosm experiment with the fungicide azoxystrobin of
Amador et al. (2024), *Aquatic Toxicology* 267, 106828,
<https://doi.org/10.1016/j.aquatox.2023.106828>. Its data are licensed CC BY
4.0: if you use them, cite the article. `data-raw/mesocosm.R` shows how the
files in `data/` were prepared from the raw data distributed with the R
package [bmassa](https://github.com/STABLE-uv/bmassa); you do not need it to
run the code of the book.

## Versions

The results printed in the book were produced with the package versions in
`package-versions.csv`. Newer versions may give slightly different numbers
in the last decimals of some models. To install a specific version of a
package, use `remotes::install_version("glmmTMB", version = "x.y.z")`.

## Licence

The code is released under the MIT licence (see `LICENSE`): you may use,
modify and share it, keeping the copyright notice. The data of study 6 keep
their own licence, CC BY 4.0, and must be cited as described above.

## Citation

See `CITATION.cff`. The book: Amador P. *R Basics for Quantitative Ecology:
Create, Explore and Model Your Own Data*. Quantitative Ecology in Practice,
volume 1. València. ISBN 978-84-09-96746-9. The materials of the first
edition are archived at Zenodo: <https://doi.org/10.5281/zenodo.25289097>.
