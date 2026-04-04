# Statistical Analysis of Global Happiness Index and Macroeconomic Variables

## Project Overview
This project aims to investigate the substantive impact of macroeconomic, social structural, and public health indicators on the subjective happiness index of citizens across various countries in the post-pandemic era (2023). Given that countries at different stages of economic development exhibit highly heterogeneous social mechanisms and resource distributions, this study categorizes global samples into three subsets—Least Developed, Developing, and Developed—based on United Nations and Investopedia standards. Multiple Linear Regression models are independently constructed and evaluated for each subset.

## Data Dictionary
The structured dataset utilized in this study contains one dependent variable ($Y$) and six independent variables ($X$):

* **Dependent Variable**
    * `Happiness_Index`: National Happiness Index (quantified score based on public opinion polls)
* **Independent Variables**
    * `Salaries`: Average salary level
    * `Working_Hours`: Average working hours
    * `Tertiary_Rate`: Tertiary education enrollment rate
    * `Population`: Total national population
    * `GDP_per_capita`: Gross Domestic Product per capita
    * `Life_Expectancy`: Life expectancy at birth

## Analytical Pipeline & Methodology
The R script (`World_Happiness.R`) follows a standard statistical modeling workflow, structured into the following core phases:

### Phase 0: Sample Validation & Exclusion (Least Developed Countries)
* **Exclusion Rationale**: Through initial Exploratory Data Analysis (EDA), the sample size for the Least Developed subset was found to be critically small ($n=9$). Forcing a full model with 6 features would result in a severe lack of residual degrees of freedom, leading to unstable variance estimation and spurious fit. To maintain the accuracy and validity of statistical inference, this subset was strictly excluded from the primary analysis.

### Phase 1 & 2: Multicollinearity Diagnostics
To prevent the inflation of standard errors caused by overlapping feature information, strict collinearity diagnostics were performed on the Developing and Developed subsets:
* **Pearson Correlation Matrix**: Screened for highly correlated variable pairs with an absolute correlation coefficient of $|r| > 0.6$.
* **Pairwise Variance Inflation Factor (VIF)**: Dynamically constructed bivariate local models for the identified highly correlated pairs to conduct VIF testing, ensuring that the retained features satisfied the condition of $VIF < 10$.

### Phase 3: Feature Selection via AIC & Union Model Construction
Discarding the subjective elimination method solely reliant on P-values, this study employs the **Akaike Information Criterion (AIC)** as the optimization metric for balancing model goodness-of-fit and complexity.
* **Algorithm Cross-Validation**: Independently executed `Forward Selection`, `Backward Elimination`, and bidirectional `Stepwise Regression` for each subset.
* **Union Model**: To maximize the retention of macroeconomic variables with potential explanatory power, the features selected by the three aforementioned algorithms were extracted and combined (Union) to construct the final test model.

### Phase 4: Model & Residual Diagnostics
Fundamental assumption tests were conducted on the finalized multiple regression models:
* **Normality Test**: Utilized Q-Q Plots to examine whether the residuals follow a normal distribution.
* **Homoscedasticity Test**: Utilized Residuals vs Fitted Plots to verify the assumption of equal variances, ensuring the Ordinary Least Squares (OLS) estimators possess the Best Linear Unbiased Estimators (BLUE) property.

## Environment & Execution

### Dependencies
This project is developed using R. Please ensure your environment has the following core packages installed:
* `tidyverse`: For data importation, cleaning, and structural manipulation.
* `MASS`: For model construction using the `stepAIC` algorithm.
* `car`: For multicollinearity diagnostics using the `vif` function.

### How to Run
1. Place the dataset `World_Happiness_Index.csv` and the script `World_Happiness.R` in the same working directory.
2. Execute the script in R or RStudio. The console will sequentially output the correlation matrices, VIF diagnostic reports, feature selection results, and the `summary()` statistical outputs of the final models for each phase.
