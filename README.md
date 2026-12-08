# RECON · Payment Reconciliation Intelligence

**Nouha Boukhris | Independent internship portfolio | R · Statistical process control · Power BI**

A payments team has 40 investigation slots per day. When unmatched payments rise, should it add capacity or investigate a process failure? RECON uses daily volume, a statistical control limit and the cost of missed events to make that distinction in a synthetic payment operation.

[Read the 14-page business and technical report](report/RECON_LaTeX_Report.pdf) · [Explore the five dashboard pages](dashboard/dashboard.pdf) · [Reproduce the analysis](REPRODUCIBILITY.md)

![Executive Overview from the final Power BI export](dashboard/overview.png)

## Two days, two decisions

Across 50 days, the case study records 881 unmatched payments out of 26,500 eligible. Two constructed monitoring days illustrate why an alert based on count alone can send a team in the wrong direction. [Daily monitoring data](snapshot/tables/daily_monitoring.csv)

| Day | Unmatched / eligible | What the team sees | Decision |
|---|---:|---|---|
| 36 | 60 / 2,000 (3.0%) | Volume pushes workload 20 above capacity. The rate stays within its control limits. | Review staffing and backlog. |
| 43 | 36 / 500 (7.2%) | Workload fits capacity. The rate exceeds the 5.71% upper control limit. | Investigate the reconciliation process. |

## Choosing an alert threshold

The conventional three-sigma rule anchors the case study. In a separate policy experiment, **2.90 sigma** maximizes average detection on the evaluated grid while keeping the maximum marginal upper-alert false-positive rate at **0.499%**. Average statistical detection reaches **82.72%**, but the weakest scenario reaches only **40.44%**. [Executive metrics](snapshot/tables/executive_kpis.csv)

Under the primary cost assumptions, that policy saves an estimated **$233.92 per year** against the conventional rule. The cheaper 2.05-sigma policy breaches the risk limit at **3.17%**. These modeled costs depend on event prevalence, investigation costs and missed-event costs. [Policy comparison](snapshot/tables/economic_policy_comparison.csv)

## Architecture

| Layer | Implementation | Output |
|---|---|---|
| Synthetic operations | R scripts 01–08 generate seeded daily counts, estimate a baseline, validate the p-chart against qcc and classify capacity and statistical exceptions. | Daily monitoring and action register |
| Detection experiment | Scripts 09–13 simulate 300,000 days and evaluate the same observations under two reference methods. | Paired performance, volume sensitivity and baseline uncertainty |
| Policy selection | Scripts 14–16 compare thresholds under a false-positive limit and illustrative financial assumptions. | Statistical and economic policy comparisons |
| Reporting contract | Scripts 17–18 validate and export analytical tables and Excel workbooks. | [38 reporting tables](snapshot/tables), [table grains](dictionary/table_dictionary.csv) and [field definitions](dictionary/field_dictionary.csv) |
| Decision support | Power BI adds DAX measures, relationships and interactions across five pages. | [Editable project](dashboard/RECON.pbip), [measures](dashboard/RECON_All_Measures.dax) and [validation evidence](evidence/README.md) |

## Limits of interpretation

The binomial model assumes independent outcomes. Clustering, seasonality or changes in the payment mix could alter alert behavior. The false-positive constraint averages over modeled baseline uncertainty. The two reference methods share observations, and scenario weights affect pooled detection rates. Capacity and unit costs are illustrative. Operational use would require calibration against real reconciliation data. [Model assumptions](dictionary/analytical_assumptions_and_limitations.txt)
