# Manuscript

Target journal: *Chronobiology International* (Taylor & Francis).

| File | Contents |
|:-----|:---------|
| `manuscript.qmd` | Manuscript source (title page, main text, tables and figures). |
| `manuscript.docx` | Rendered manuscript, ready to share with coauthors or submit. |
| `ref.docx` | Word reference document that sets fonts, line numbers and styles. |
| `misc/ref.bib` | Bibliography (BibTeX). |
| `misc/taylor-and-francis-council-of-science-editors-author-date.csl` | Taylor & Francis CSE author-date citation style. |
| `submission/` | Figures as separate TIFF files (300 dpi) for upload to the journal. |
| `versioning/` | Earlier versions of the manuscript received from coauthors. |

## Render

From the repository root:

```
Rscript R/figures-manuscript.R
quarto render manuscript/manuscript.qmd
```

The figures are static images in `../figures/`; tables are written by hand from the statistical report (`docs/index.qmd`), so any change in the analysis must be copied into the tables and text.
