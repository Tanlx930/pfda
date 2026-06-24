# Programming for Data Analysis (R)

> Exploratory data analysis and visualization in R — from raw datasets to publication-ready charts and insights.

![R](https://img.shields.io/badge/Language-R-276DC3?logo=r&logoColor=white)
![ggplot2](https://img.shields.io/badge/Visualization-ggplot2-1f77b4)
![License](https://img.shields.io/badge/license-Academic-blue)

---

## Overview

This project covers the **full data-analysis lifecycle in R** — loading raw data, cleaning, transforming, performing descriptive and inferential analysis, and producing publication-ready visualisations. Each team member contributed an individual analytical question and then merged findings into a unified report.

---

## Module / Course

- **Module Code:** CT127-3-2-PFDA
- **Course:** Programming for Data Analysis
- **Institution:** Asia Pacific University
- **Project Type:** Group + Individual Analyses

---

## Analysis Topics

Each `.R` script tackles a focused analytical question:

| File | Topic |
|---|---|
| `1.3.R` | Initial data exploration and summary statistics |
| `2.1.3.R` / `2.1.4.R` / `2.1.5.R` | Group-level analysis on shared dataset |
| `2.2.3_TanLiXuan_Individual.R` | Individual analytical question — descriptive |
| `2.2.4_TanLiXuan_Individual.R` | Individual analytical question — comparative |
| `2.2.5_TanLiXuan_Individual.R` | Individual analytical question — visualization-driven |

---

## Tech Stack

| Layer | Technology |
|---|---|
| Language | R |
| Visualization | `ggplot2` |
| Data wrangling | `dplyr`, `tidyr` |
| I/O | base R (`read.csv`) |
| Reporting | RMarkdown / DOCX |

---

## Project Structure

```
r-pfda/
├── 1.3.R                                      # Exploration
├── 2.1.3.R / 2.1.4.R / 2.1.5.R                # Group analyses
├── 2.2.3 / 2.2.4 / 2.2.5_TanLiXuan_Individual.R  # Individual analyses
├── Dataset/                                   # Raw input data
├── Final_Graph/                               # Exported plots
└── docs/
    └── PFDA_Assignment_Group17.docx           # Full report
```

---

## Getting Started

```bash
# 1. Install R from https://cran.r-project.org/

# 2. Install required packages
R -e "install.packages(c('ggplot2', 'dplyr', 'tidyr'))"

# 3. Run an individual script
Rscript 2.2.3_TanLiXuan_Individual.R
```

Or open the scripts in **RStudio** for interactive exploration.

---

## Sample Outputs

> _Add representative charts from the Final_Graph folder here — e.g. bar charts, time-series plots, distribution histograms._

---

## Documentation

- Full group report: `PFDA_Assignment_Group17.docx` / `CT127-3-2-PFDA-Group17.pdf`
- Datasets: `AssignmentDatasets.rar`
- Charts: `Final_Graph/`

---

## License

Academic project. Source provided for portfolio reference; not for commercial reuse.
