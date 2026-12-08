# Reproduce RECON

## R analysis

Start in the repository root with R 4.5.1. Install the analytical dependencies in R:

```r
install.packages(c("tidyverse", "ggplot2", "patchwork", "qcc", "scales", "openxlsx", "readxl"))
```

The source uses qcc 2.7. See [tested package versions](evidence/R-environment.txt) when reproducing on another machine. The project has no dependency lockfile. The tidyverse installation supplies readr, tidyr, purrr and lubridate.

```sh
Rscript --vanilla scripts/rebuild.R
```

The runner creates a fresh build directory, then evaluates the 18 original scripts in order in one R session. Some stages source earlier scripts themselves. The runner suppresses interactive data-viewer windows. Run it with a fresh build directory each time. Generated analytical CSVs appear in `build/powerbi/data/final/` and workbooks in `build/powerbi/data/workbook/`. The publication snapshot contains the accepted reporting CSVs and the compatible workbook used by the dashboard.

## Power BI

On Windows, open `dashboard/RECON.pbip` in Power BI Desktop with project-format support. In Transform data → Manage parameters, set **WorkbookPath** to the full local path of `snapshot/RECON_PowerBI_Data_Compatible.xlsx`. Apply changes and refresh. The 38 imports reference named Excel tables. The project uses a relative report-to-model connection. Its initial load may require setting the parameter before visuals populate. Use the [accepted PDF export](dashboard/dashboard.pdf) for comparison.

## LaTeX report

Compile `report/main.tex` from the report directory with XeLaTeX twice, or upload that directory to Overleaf and select XeLaTeX. Keep the five figure files alongside the source in `figures/`. The supplied PDF is the approved 14-page layout with the private workspace link on page 12 replaced for distribution. The editable source contains the same text change. A fresh LaTeX compilation was not verified locally.

### Stage 11 handoff

The original project retained a recovery manifest for eight performance and uncertainty tables. Script 11 computes those tables and three quality-test tables in memory. Script 17 expects the CSV files on disk. The runner writes the eleven computed objects immediately after script 11. It uses no saved upstream data. The compatible Excel workbook is a curated dashboard input. Stage 18 produces the analytical and documentation workbooks.

To verify every rebuilt table against the accepted snapshot, run this command from the repository root on macOS or Linux with shasum installed:

```sh
(cd build/powerbi/data/final && shasum -a 256 -c ../../../../evidence/reporting-tables.sha256)
```
