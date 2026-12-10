
# FRApp

<!-- badges: start -->

<!-- badges: end -->

**FRApp** is an R package providing a Shiny application with a
user-friendly interactive interface for fitting nonlinear mixed-effects
regression models with an asymptotic exponential functional relationship
to hierarchically structured data. The package provides tools for
efficient data analysis and visualization.

The package includes data from Fluorescence Recovery After
Photobleaching (FRAP) experiments on actin dynamics in dendritic spines.

To explore all the functionalities of **FRApp**, a comprehensive guide
is available in a dedicated vignette.

## How to install **FRApp**

To use the **FRApp** application, first download and install
[R](https://www.r-project.org/). You can also install
[RStudio](https://docs.posit.co/ide/user/?ref=rstudio-legacy#rstudio-ide-oss-downloads).

You can install the package from CRAN by executing the following command
in the R console:

``` r
install.packages("FRApp")
```

You can install the development version of **FRApp** from
[GitHub](https://github.com/) with:

``` r
# install.packages("devtools")
devtools::install_github("gioiadc/FRApp")
```

## How to launch **FRApp**

To load the package, run the command:

``` r
library(FRApp)
```

You must execute this command every time you restart R.

To launch the Shiny app, run:

``` r
FRApp()
```

The application opens automatically in the browser by default.

**FRApp** allows you to:

- load your own data or the example dataset;
- specify up to three nested hierarchical levels, including levels
  without random effects (ID only);
- estimate and compare exponential mixed-effects models, with
  experimental-condition interactions, residual variance functions and
  discrete autoregressive correlation structures;
- visualize estimated recovery curves and diagnostic plots;
- download a model report and export data and fitted model objects.

<figure>
<img src="man/figures/FRApp1.png" style="width:90.0%"
alt="FRApp front page: mixed-effects model" />
<figcaption aria-hidden="true">FRApp front page: mixed-effects
model</figcaption>
</figure>

## FRApp functionalities

The **Fit the model** button allows you to estimate the model. At the
end of the estimation process, the following results appear on the right
side of the application:

- structured model results, including the hierarchy, fixed-effect
  estimates, random-effect standard deviations, residual structure and
  model fit criteria;
- approximate 95% confidence intervals, when available;
- estimated recovery curves based on fixed-effects predictions, with
  random effects set to zero (not marginal mean curves);
- diagnostic plots: normalized residuals versus conditional fitted
  values and a normal Q-Q plot of normalized residuals;
- the full technical model summary.

Model fitting is performed with the `nlme` function using maximum
likelihood. Hierarchical levels without random effects contribute to the
nested grouping identifiers but are not included in the random-effects
structure. At least one level must include random effects.
Autoregressive correlation is defined by observation lags within
time-ordered series, rather than actual elapsed time.

You can save models for model comparison with the **Add to model list**
button in the *Model list* section. Saved models must have different
names. When multiple models are saved, the table at the bottom of the
page displays the number of estimated parameters, AIC, BIC and
log-likelihood. Meaningful comparisons require models fitted to the same
response and observations using comparable likelihoods.

The **Reset model list** button allows you to delete the saved models
from the list.

From the drop-down menu in the *Download* section, you can select a
saved model and download a report or fitted model objects.

The **Report** button exports a PDF document containing the model
specification, structured results, recovery curves, diagnostic plots,
full technical summary, fitting warnings and software information.

The **RData** button exports an RData file containing eight objects:

- `dataAug`: the original dataset augmented with nested grouping
  identifiers;
- `fit`: the fitted model object;
- `pred`: predictions returned by `predict.nlme`;
- `CI`: approximate 95% confidence intervals or the estimation error if
  unavailable;
- `resid`: response residuals;
- `raneff`: estimated random effects at the fitted hierarchical levels;
- `modelResults`: augmented data with population and conditional fitted
  values and response, Pearson and normalized residuals;
- `modelInfo`: model metadata and software information.

The `dataAug`, `modelResults` and `resid` objects retain the original
observation order. The `pred` and `raneff` objects retain the native
output structure returned by `nlme`. To avoid overwriting existing
columns in `modelResults`, input data should not use the generated names
`.fitted_population`, `.fitted_conditional`, `.residual_response`,
`.residual_pearson` or `.residual_normalized`.

For further details and the FRAP example analysis, see the package
vignette.

## References

As a reference for the construction of the model and the different
options to specify, we refer to the book: Pinheiro, J., & Bates, D.
(2006). Mixed-effects models in S and S-PLUS. Springer Science &
Business Media.

As a reference for the FRAP data analysis example: Di Credico, G.,
Pelucchi, S., Pauli, F. et al. Nonlinear mixed-effects models to analyze
actin dynamics in dendritic spines. *Scientific Reports* 15, 5790
(2025). <https://doi.org/10.1038/s41598-025-87154-w>
