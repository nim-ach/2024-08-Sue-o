# Sleep, chronotype and social jetlag in adolescents from Punta Arenas

Data, analysis code and manuscript for the study *Sleeping Against the Clock: Chronotype-Related Sleep Restriction in Adolescents Living in Subantarctic Patagonia* (Universidad de Magallanes; ethics approval No. 37/CEC-UMAG/2023).

## Repository structure

| Path | Contents |
|:-----|:---------|
| `data-raw/` | Raw questionnaire exports (`raw_puq.csv`, Punta Arenas; `raw_scl.xlsx`, Santiago), cleaned tables (`data_*.csv`), the code book (`code_book.pdf`) and the cleaning script `prep-data.r`. |
| `data/sleep.RData` | Analysis dataset (Punta Arenas) created by `data-raw/prep-data.r`. |
| `R/` | Analysis scripts: descriptives, comparisons, correlations, and `figures-manuscript.R` for the manuscript figures. |
| `docs/` | Full statistical report in Spanish (`index.qmd`, rendered to `index.html` and `index.docx`). All numbers in the manuscript come from this report. |
| `figures/` | Manuscript figures (PNG), written by `R/figures-manuscript.R`. |
| `manuscript/` | Manuscript in Quarto, bibliography, reference document, submission files and earlier versions. See `manuscript/README.md`. |

## How to reproduce

Run every command from the repository root (open `2024-08 Sueño.Rproj` in RStudio, or `cd` into the folder).

1. Clean the data (optional, `data/sleep.RData` is already included):
   `Rscript data-raw/prep-data.r`
2. Render the statistical report:
   `quarto render docs/index.qmd`
3. Make the manuscript figures (PNG in `figures/`, TIFF in `manuscript/submission/`):
   `Rscript R/figures-manuscript.R`
4. Render the manuscript:
   `quarto render manuscript/manuscript.qmd`

## Dependencies

- R (4.3 or later) with the packages `data.table`, `ggplot2`, `writR`, `MASS`, `gtsummary`, `correlation` and `knitr`.
- [Quarto](https://quarto.org) (1.4 or later).

`writR` can be installed from GitHub: `remotes::install_github("matcasti/writR")`.
