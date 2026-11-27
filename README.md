# Argentina’s Bioeconomy Tool

English edition of the Shiny companion to the [Bioeconomy Workshop](https://renatovargas.github.io/bioeconomy-workshop/). Explore Argentina’s 2018–2023 supply and use tables, value added, and input use multipliers. Reclassify products and activities and compare your scenario with the original results.

## Run locally

```sh
Rscript -e 'install.packages(c("shiny", "bslib", "dplyr", "tidyr", "stringr", "stringi", "readxl", "writexl", "reactable", "plotly"))'
Rscript -e 'shiny::runApp(host = "127.0.0.1", port = 3838)'
```

Open [the local app](http://127.0.0.1:3838/). Scenario workbooks saved by either language edition can be opened in the English app. Shared scenario links encode the original INDEC codes and category numbers.

## Update the data

The [workshop repository](https://github.com/renatovargas/bioeconomy-workshop) owns the bilingual lookup workbook and the SUT dataset. After regenerating the workshop data, run this command from the tool repository to copy the current data and English display terms.

```sh
Rscript scripts/actualizar-datos.R ../bioeconomy-workshop
```

## Deploy

The existing application uses Posit Connect Cloud. Select this repository, the branch containing the English app, and `app.R` as the entry point. If you change R dependencies or refresh the data before deploying, regenerate `manifest.json` with `rsconnect::writeManifest()`. Set `WORKSHOP_TOOL_URL` to the new app URL when rendering the Quarto workshop.
