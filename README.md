# Who supports Ukraine, and how?

**Marharyta Pinchuk, Kostiantyn Serikov and Vladyslava Kuriacha**
Group project in R, Kyiv School of Economics, December 2026

The United States ranked first in euros and 17th when allocations were measured against 2022 GDP. Denmark, Estonia and Lithuania led on that second measure. We used the Kiel Ukraine Support Tracker to examine how donor rankings change with the denominator, what each donor funds and how support changed over time.

![Military, humanitarian and financial shares of allocations for 43 donors](figures/11-aid-mix.png)

## Findings

- The United States and the European Commission and Council together allocated €222.8 billion, about 56% of the €399.7 billion total. [Top five donors](figures/08-top-donors.png)
- Countries closer to Moscow tended to allocate a higher share of GDP. This comparison describes an association. It cannot establish causality. [Country rankings](figures/09-rankings.png) · [Distance and aid effort](figures/10-distance.png)
- The largest monthly increase for a single donor group was €20.4 billion from NATO countries outside the EU in October 2024. EU institutions accounted for the next largest increase, €10.9 billion in June 2026. [Cumulative allocations](figures/13-timeline.png) · [Monthly increases](figures/14-peaks.png)
- The median positive package was €150 million for EU institutions and €7 million for EU countries. Only ten commitments include both promised and delivered amounts, so the delivery comparison has limited coverage. [Package sizes](figures/16-package-size.png) · [Tracked deliveries](figures/15-delivery.png)

## Reproduce the analysis

From the repository root, install the R packages once and run the script.

```sh
Rscript -e 'install.packages(c("tidyverse", "ggrepel", "ragg"), repos="https://cloud.r-project.org")'
Rscript analysis.R
```

[analysis.R](analysis.R) reads [data/aid.csv](data/aid.csv), prints summary tables, checks key totals and exports eight PNG files to [figures](figures/). File numbers follow the presentation order, including the cover. We tested the script with R 4.5.2, tidyverse 2.0.0, ggplot2 4.0.3, ggrepel 0.9.8 and ragg 1.5.2.

## Data and scope

The team used the Bilateral Assistance sheet from the Kiel Institute’s Ukraine Support Tracker, World Bank GDP data for 2022 in euros and distances from donor capitals to Moscow. The analysis starts from the team's cleaned snapshot. The original workbook and the initial cleaning and GDP conversion code are outside this repository.

The included extract retains ten fields from the team's 18-column file. To recreate the extract, place the original cleaned file named `kiel_full.csv` in the project root and run `Rscript prepare.R`. This optional step leaves out free-text descriptions and unused fields.

- **Coverage.** The dated observations span January 2022 through October 2026. The timeline omits 28 allocation rows without a month. Overall totals include their recorded amounts. All amounts use current euros.
- **Measures.** The 3,035 allocation rows and 313 commitment rows overlap economically. We sum each measure separately. The GDP comparisons exclude the two EU institutions and cover 41 countries.
- **Package identifiers.** The 3,348 rows contain 3,336 distinct package IDs. Several IDs recur in different months. We retain the dated rows for totals and group by donor group and package ID for package sizes. The box plots use only positive package totals and show percentiles across all groups.
- **Missing values.** Monetary totals omit missing amounts. Months without recorded allocations for a donor group add zero to its cumulative series. A missing delivery value does not establish that a donor delivered nothing.
