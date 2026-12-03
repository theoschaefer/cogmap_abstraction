## Computational Modeling

Here, we provide information for how to fit the category learning models and how to compute the proximity values in the feature inference task using these models.

### Setup

We fit the two models as Bayesian models in the R statistics environment using the cmdstanr package.

Two of the used packages cannot be installed from CRAN:

- First, install cmdstanr using these instructions: https://mc-stan.org/cmdstanr/articles/cmdstanr.html
- Second, clone `rutils` and install the local package with `devtools::install("path/to/rutils")`. [rutils repository](https://github.com/MirkoTh/rutils)

Download `behavior-categorisation-train_data.csv` and `behavior-categorisation-transfer_data.csv` from `behavior.zip`. Copy both CSVs into `analysis/modeling/data/`. [Zenodo data archive](https://doi.org/10.5281/zenodo.22809081)

### Fitting the Categorization Models

Run `analysis/modeling/scripts/fit-all-participants.R`.

### Comparing Predictions of the Two Categorization Models for the Feature Inference Task

Copy `behavior-inference_data.csv` from `behavior.zip` into `analysis/modeling/data/infpro_task-cat_beh/`. Then run `analysis/modeling/scripts/feature-inference.R`.

It generates a lookup table with distance values for both gaussian prototype and GCM exemplar models which can be converted to prototype and exemplar proximity values for the behavioral analysis.
