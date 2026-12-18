# Where should HSG open a campus in the United States?

A GIS multi-criteria suitability analysis in R that ranks all 387 US metropolitan areas as locations for a University of St.Gallen (HSG) campus.

Group 5 · *Turning Geographic Information into Business Insights* · University of St.Gallen · December 2026

![Suitability score of the 56 eligible metropolitan areas](output/figures/fig3_score_ahp.png)

## Result

| Rank | Metro area | Score |
|---:|:--|---:|
| 1 | **New York** | **2.46** |
| 2 | Boston | 1.48 |
| 3 | Los Angeles | 1.46 |
| 4 | Washington | 1.34 |
| 5 | Chicago | 1.09 |

New York comes first in all 287 one-weight-at-a-time runs, in 99.99 % of 10,000 random weight sets around the AHP weights and in 83 % of 10,000 completely random weight sets. Second place is open between Boston and Los Angeles. Much of New York's lead comes from size: with 16 to 19 % of the weight on size-related factors Boston leads (below that, Washington), and scored per inhabitant Boston comes first.

## AHP weights

**New York ranks first under all three sets of weights.** Second place goes to Washington with Weightings 1 and 3, Los Angeles with Weighting 2, and Boston when we combine all three.

The [AHP workbook](data/Weights_Calculation_AHP_final.xlsx) compares seven factors in pairs using the Analytic Hierarchy Process (AHP). The columns below follow the workbook's sheet order. [Section 4 of the R analysis](02_analysis.R#L106-L133) takes the geometric mean of each factor's three weights, then rescales the results to sum to 100%.

| Factor | Weighting 1 | Weighting 2 | Weighting 3 | **Combined** |
|:--|--:|--:|--:|--:|
| F1 Innovation | 11.79% | 7.11% | 11.15% | **10.35%** |
| F2 Corporate ecosystem | 30.78% | 13.62% | 29.63% | **24.51%** |
| F3 Partner universities | 6.48% | 24.18% | 6.47% | **10.64%** |
| F4 Student market | 11.79% | 13.62% | 19.80% | **15.56%** |
| F5 Airport accessibility | 6.48% | 7.11% | 5.31% | **6.62%** |
| F6 Academic ecosystem | 18.88% | 27.24% | 15.20% | **21.01%** |
| F7 Economic potential | 13.80% | 7.11% | 12.44% | **11.31%** |

<details>
<summary><strong>View all three pairwise comparison tables</strong></summary>

Each preview pairs the comparisons in `C3:I9` with the weights in `J14:J20`. Read across a row to compare it with each column. For example, in Weighting 1, the 4 in row F2, column F3 means the corporate ecosystem was rated four times as important as partner universities.

![Weighting 1 – US Student. Corporate ecosystem has the highest weight at 30.78%.](output/figures/ahp_matrix_1.png)

![Weighting 2 – US Student. Academic ecosystem has the highest weight at 27.24%.](output/figures/ahp_matrix_2.png)

![Weighting 3 – PHD. Corporate ecosystem has the highest weight at 29.63%.](output/figures/ahp_matrix_3.png)

</details>

### Try a different set of priorities

How would the ranking change if HSG put more emphasis on nearby partner universities?

1. In a local copy of the workbook, duplicate a `Weighting` sheet. Give it a distinct name and record whose judgments it represents or label it as a hypothetical scenario.
2. Fill in the 21 blue cells above the diagonal in `C3:I9`. Use `1` for equal importance, `2` to `9` to favor the row factor, or a reciprocal such as `=1/3` to favor the column factor. Save the recalculated workbook.
3. In [`02_analysis.R`](02_analysis.R#L112-L133), append the sheet name to `ahp_sheets` to include it in the combined weights, or use that name alone to test it separately.
4. Save a copy of the [original ranking](output/tables/top10.csv) before you [rerun the analysis](#how-to-run-it). Compare the two top tens and use the factor scores to explain which cities moved and why.

Use the consistency ratio from R to check your comparisons. R uses all seven factors, while the workbook's `C35` formula averages only the first four. Review judgments if the ratio reaches 0.10 or higher.

## Method

```mermaid
flowchart TD
    A["387 US metropolitan areas<br/>(MSAs, 2023 delineation)"] --> B{"Constraint C1<br/>≥ 1 million inhabitants"}
    B -->|"331 excluded"| X["Not eligible"]
    B -->|"56 eligible"| C["Seven factors"]

    subgraph F["Factors and AHP weights"]
        F1["F1 Innovation · 10.4 %"]
        F2["F2 Corporate ecosystem · 24.5 %"]
        F3["F3 Partner universities · 10.6 %"]
        F4["F4 Student market · 15.6 %"]
        F5["F5 Airport accessibility · 6.6 %"]
        F6["F6 Academic ecosystem · 21.0 %"]
        F7["F7 Economic potential · 11.3 %"]
    end

    C --> F
    F --> Z["z-scores over the 56 eligible MSAs"]
    W["AHP: normalized geometric mean<br/>of three sets of factor weights"] --> S
    Z --> S["Suitability score<br/>= weighted sum of z-scores"]
    S --> R["Ranking<br/>New York · Boston · Los Angeles · Washington · Chicago"]
    S --> T

    subgraph T["Robustness"]
        T1["One weight at a time<br/>−20 % to +20 %, 287 runs"]
        T2["Monte Carlo around AHP weights<br/>10,000 draws"]
        T3["Monte Carlo, free weights<br/>10,000 draws"]
        T4["Size check<br/>score per inhabitant"]
    end
```

| Step | Choice |
|:--|:--|
| Units | 387 metropolitan statistical areas (MSAs), July 2023 delineation |
| Constraint C1 | at least 1 million inhabitants in 2025: 56 MSAs remain |
| F1 Innovation | Innovation Intelligence Index (StatsAmerica) |
| F2 Corporate ecosystem | location quotient of finance and professional services, NAICS 52 + 54 (BLS, 2025) |
| F3 Partner universities | 24 HSG partners, each counted as exp(−distance / 100 km) |
| F4 Student market | bachelor's degrees per year, mean 2022 to 2024 (IPEDS) |
| F5 Airport accessibility | km to the nearest airport with more than 10,000 boardings (FAA, 2025), reversed |
| F6 Academic ecosystem | AACSB-accredited business schools in the MSA (AACSB, December 2026) |
| F7 Economic potential | GDP 2024 (BEA), logged |
| Normalization | z-scores over the 56 eligible MSAs |
| Weights | [AHP weights and pairwise comparison tables](#ahp-weights) |
| Score | weighted sum of the seven z-scores |
| Sensitivity | one weight at a time (−20 % to +20 %, 287 runs); 10,000 random weight sets around the AHP weights; 10,000 free random weight sets (seed 2026) |

## Figures

### The constraint: metro areas with at least 1 million inhabitants
![Constraint map](output/figures/fig1_constraint.png)

### The seven factors (z-scores)
![Factor maps](output/figures/fig2_factors.png)

### How stable is each rank?
![Rank ranges under the three sensitivity tests](output/figures/fig4_rank_ranges.png)

### Monte Carlo: share of draws in first place and in the top five
![Monte Carlo shares](output/figures/fig_monte_carlo_shares.png)

### The role of size: score per inhabitant
![Score per inhabitant](output/figures/fig5_score_per_inhabitant.png)

## How to run it

1. Open `HSG_US_Campus.Rproj` in RStudio.
2. Install the packages once: `install.packages(c("dplyr", "readr", "readxl", "sf", "ggplot2", "ggrepel"))`
3. Open `02_analysis.R` and run it block by block from top to bottom (Ctrl/Cmd + Enter).

| File | What it does |
|:--|:--|
| `02_analysis.R` | The analysis: constraint, z-scores, AHP weights, suitability score, the three sensitivity tests, the size check, maps and charts. Reads `data/msa_dataset.csv`. About ten seconds. |
| `01_prepare_data.R` | Builds `data/msa_dataset.csv` from the public downloads in `data/raw/`. Only needed to rebuild the data set. About 15 seconds. |
| `data/msa_dataset.csv` | One row per metropolitan area (387): population and the raw values of the seven factors. |
| [`data/Weights_Calculation_AHP_final.xlsx`](data/Weights_Calculation_AHP_final.xlsx) | Pairwise comparisons and [factor weights](#ahp-weights) for each of the three weightings. |
| `data/maps/` | Census Bureau cartographic boundary files 2023 (states and metropolitan areas). |
| `data/raw/` | The public downloads that `01_prepare_data.R` reads. Sources and retrieval dates are in [`data/SOURCES.csv`](data/SOURCES.csv). |
| `output/figures/` | The figures above. |
| `output/tables/` | Top ten (`top10.csv`) and the sensitivity results per city (`weight_tests.csv`). |

## Data sources

U.S. Census Bureau (population, delineation, boundaries), Bureau of Labor Statistics QCEW (employment), Bureau of Economic Analysis (GDP), NCES IPEDS (degrees, institutions), FAA (airports, enplanements), StatsAmerica / Indiana Business Research Center (Innovation Intelligence Index), AACSB International (accredited schools) and HSG's list of partner universities. Full URLs and dates are in [`data/SOURCES.csv`](data/SOURCES.csv).
