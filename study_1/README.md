# Study 1: Early-life factors and autism likelihood

Study 1 examines how factors during pregnancy and around birth relate to the
likelihood of autism. It also estimates how that likelihood may change under
one-factor and joint changes to those factors.

## Analysis plan and current status

The planned SEED analysis will include a primary model and a secondary model
that adjusts for additional variables. To keep their results comparable, both
models will be fit to the same imputed data. Consistent with recommendations
to include all relevant variables in imputation, the imputation model will
use the broader set of variables from the secondary model. Extra variables
can also be used for imputation only, as specified in the configuration file.
For example, the NHANES pilot uses education in this way.

The planned SEED data are held in a protected research environment and are
not included in this repository. The current report workflow is tested with
public data from the National Health and Nutrition Examination Survey
(NHANES), using diabetes as the outcome.

## Reports and source

The NHANES pilot supported the protocol paper, “A Protocol for Comparing the
Causal Impact of Prenatal and Perinatal Factors on Autism,” in press at
*Observational Studies*. The reports prepared for that paper are preserved in
[`archive/pre_imputation_update_2026-12-06/`](archive/pre_imputation_update_2026-12-06/).

- [Study 1 analysis](https://cochran4.github.io/wadsi/reports/study_1.html)
- [Study 1 sensitivity analyses](https://cochran4.github.io/wadsi/reports/study_1_sensitivity.html)

The Quarto source files are [`study_1.qmd`](study_1.qmd) and
[`study_1_sensitivity.qmd`](study_1_sensitivity.qmd).

The NHANES data are publicly available, but they are not our datasets, so we
have chosen not to share them here. You can still read the finished reports
at the links. If you would like to try the analysis workflow yourself, see
the example below, which uses simulated SEED-like data.

## Try It with Simulated Data

Our main study will use data from the Study to Explore Early Development
(SEED), a study of autism in young children. You don't need access to those
data to see how our code works. We have provided a made-up dataset, designed
to look like SEED data, that you can use to run our main analysis. Because
no real children are in it, the results don't tell us anything about autism.
We also plan a second, more detailed analysis, but there is no practice
example for it yet.

The example files are in [`synthetic_example/`](synthetic_example/):

- **Configuration:** [`synthetic_config.yaml`](synthetic_example/synthetic_config.yaml)
- **Simulated dataset:** [`synthetic_seed_asd_data.csv`](synthetic_example/data/synthetic_seed_asd_data.csv)

You can also experiment with the configuration file. For example, change
which available variables are included as predictors or covariates, then
render the report again. Keep variable names and types consistent with the
simulated dataset.

Both the primary and sensitivity renders run several model fits and can take
a long time.

To run the simulated primary analysis:

1. In [`study_1.qmd`](study_1.qmd), replace
   `config_path <- "config_1.yaml"` with:

   ```r
   config_path <- "synthetic_example/synthetic_config.yaml"
   ```

2. From the repository root, render the report:

   ```sh
   cd study_1
   quarto render study_1.qmd --to html --output-dir synthetic_example/outputs/reports
   ```

Analysis outputs are saved in `study_1/synthetic_example/outputs/`. The
render command directs the HTML report to
`study_1/synthetic_example/outputs/reports/`.

You can also run the sensitivity analyses on this synthetic primary-model
example. In [`study_1_sensitivity.qmd`](study_1_sensitivity.qmd), change its
`config_path` line to the same synthetic configuration, then render:

```sh
cd study_1
quarto render study_1_sensitivity.qmd --to html --output-dir synthetic_example/outputs/reports
```
