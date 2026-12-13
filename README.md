# Do Women Sell Themselves Short?

Interactive website for our replication of Exley & Kessler (2022), *The Gender Gap in Self-Promotion*, QJE 137(3).

- `index.html`: the website (summary, sections, exam questions)
- `chart.html`: interactive chart, made in R with plotly
- `table.html`: interactive results table, made in R with DT
- `code/`: the R code that creates `chart.html` (`make_chart.R`) and `table.html` (`make_table.R`)
- `data/`: the authors' data files used by the code (from https://doi.org/10.7910/DVN/YSWKHY)

To rebuild the chart and table, run from the repository root:

```sh
Rscript code/make_chart.R
Rscript code/make_table.R
```

Packages: haven, plotly, DT, htmlwidgets, sandwich, lmtest (and pandoc for self-contained HTML).

## For teammates: how to deliver the chart and table

Make your chart/table in R as usual, then save it as a standalone HTML file:

```r
library(htmlwidgets)
saveWidget(my_chart, "chart.html", selfcontained = TRUE)   # chart
saveWidget(my_table, "table.html", selfcontained = TRUE)   # table
```

Send the `.html` file **and** your `.R` script. They are uploaded to this repository,
replacing the placeholder files. The website shows them automatically.

## Hosting

GitHub Pages, deployed from the `main` branch, root folder (`/`).
