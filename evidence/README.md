# Validation evidence

## Local replication

The 18 numbered R scripts in this repository match the original project sources. The finished runner executed stages 01–18 from an empty build directory, including the stage-11 export handoff. Stages 17 and 18 passed 36 cross-stage checks and 666 reporting-quality checks, including seven critical KPI comparisons. All 38 rebuilt reporting CSVs matched the accepted snapshot byte for byte. [Clean-run checksum results](clean-run-checksums.txt). The reporting checks include structural and export tests. They measure internal consistency of simulated data.

## Archived Power BI acceptance

The [measure evaluation](measure-evaluation.json) and [report definition checks](technical-results.json) record 139 measures evaluated in the unfiltered service context, 81 visual containers across five pages and 186 resolved structured field references. For the accepted model, validation covered 38 analytical tables, 532 fields and seven analytical relationships. The semantic model also includes display and automatic date tables. The table and field dictionaries describe the analytical layer.

| Evidence | Interpretation |
|---|---|
| [Cross-stage checks](final_analytical_validation.csv) | Analytical invariants from simulation to policy selection |
| [Critical KPI checks](powerbi_analytical_validation.csv) | Expected versus exported measures |
| [Relationship checks](powerbi_relationship_validation.csv) | Key types, uniqueness and orphan counts |
| [Strict comparison](live-analytical-tables-strict.csv) and [normalized comparison](live-analytical-tables.csv) | All 721 reporting rows reconcile after normalizing a prevalence label in 36 economics rows from percentage text to its numeric equivalent |
| [Excel round trip](excel_roundtrip_validation.csv) and [column checks](excel_column_validation.csv) | Workbook-to-table consistency |

The archived acceptance applies to the original Power BI deployment. The portable dashboard substitutes a local workbook parameter for all 38 private cloud imports. Its project definitions were inspected locally. Opening the portable project in Windows Power BI Desktop, setting the parameter, refreshing, and exercising the tooltips and cross-filtering remain manual verification steps.

## Publication changes

The original PBIX, private service links, deployment metadata, raw logs, RStudio session history and technical backup archive stay outside the repository. The five-page dashboard PDF is the accepted export. The approved report matched the supplied attachment byte for byte before the private report URL was replaced in the distribution copy. The Excel package had a saved local-directory attribute removed. The published data are synthetic daily counts, modeled outcomes and aggregate scenario metrics.

The report records the evidence available when its text was approved. The local repository subsequently recovered all 18 upstream scripts. See [reproduction instructions](../REPRODUCIBILITY.md) for the additional handoff and [reference checksums](reporting-tables.sha256) for the accepted analytical output.
