Determinants of Life Satisfaction in Developed Societies (R)

An econometrics project in R examining how economic, political, socio-cultural, and environmental factors affect life satisfaction in developed countries using 2019 cross-sectional data (29 countries with complete data from an initial top-40 HDI sample).

What the project does:

Loads 2019 HDI data from baza_danych.xlsx and estimates a baseline OLS log-linear model for Life_evaluation.

Runs stepwise variable reduction with F/ANOVA tests to build a restricted model (Final), then introduces a Europe dummy and interaction terms (Eur1 and Eur2) to account for regional differences.

Tests model assumptions and diagnostics: VIF for multicollinearity, RESET tests, Chow structural break tests by Europe, White and Breusch-Pagan heteroskedasticity tests, Jarque-Bera normality tests, and residuals-vs-leverage plots.

Estimates robustness specifications (HC0 robust standard errors, WLS with 1/Social_support^2 weights, and two-step FGLS/SUMNK) and prints stargazer comparison tables.

Methods used:

Ordinary Least Squares (OLS) with log transformations on positive variables, polynomial/interaction terms, and ANOVA nested model comparisons.

Diagnostic and robustness tooling via readxl, lmtest, sandwich, tseries, car, and stargazer, plus manual Chow and White auxiliary regressions.
