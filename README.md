# Replication package

**Drivers of compliance intentions and actual tax behaviour: Consistent and inconsistent taxpayers**

Natalia Levenkohttps://github.com/nlevenko/tax-compliance-replication/edit/main/README.md

## Data

The dataset covers six annual waves (2018–2023) of the Estonian Tax and Customs Board (EMTA) tax compliance survey (7,597 respondents, 49 variables).

- `Data/emta.rds`: analysis-ready dataset.
- `Data/Codebook.csv`: variable descriptions, coding and correspondence with identifiers used in the paper.

The dataset is made available with permission from EMTA.
The original survey reports are available on the [EMTA website](https://www.emta.ee/eraklient/amet-uudised-ja-kontakt/uudised-pressiinfo-statistika/uuring-eesti-elanike-maksutahe) (in Estonian).

## Code

| File | Description |
| --- | --- |
| `00_RUN_ALL.R` | Runs all three analysis scripts. |
| `01_MEASUREMENT_MODELS.R` | Measurement models, reliability and measurement invariance. |
| `02_EMPIRICAL_ANALYSIS.R` | SEM, robustness checks, structural invariance, heterogeneity and multinomial logit models. |
| `03_DESCRIPTIVE_STATISTICS.R` | Descriptive statistics and table compilation. |

## Replication

The analysis uses R 4.4.2. Package versions are recorded in `renv.lock`.

Download or clone the repository and open `Replication.Rproj` in RStudio.. Run the following command in the R console:

```r
renv::restore()
```

If prompted to activate the project, select option 1. If R restarts, run `renv::restore()` again. Confirm the installation of packages when prompted.

Once the installation is complete, restart R and run:

```r
source("00_RUN_ALL.R")
```

Close any open output documents before running the code. Existing output files are overwritten.

## Output

All results are saved in `Output/`:

- 28 individual Word tables (Tables 1–6 and T1–T22).
- `Tables.docx`: main tables.
- `Online_Appendix_Tables.docx`: appendix tables.
- Intermediate RDS and CSV files and `sessionInfo.txt`.

## Citation

Please cite the accompanying paper when using this replication package.
