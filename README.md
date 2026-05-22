# Diamond Pricing Analysis: The 1-Carat Threshold

![Cost vs Carat Scatterplot](assets/cost-vs-carat-scatterplot.png)

## Project Overview
When consumers shop for diamonds, the "1-carat" mark is widely seen as a prestigious psychological milestone. But does crossing this seemingly arbitrary boundary actually cause a statistically significant leap in price? Or is the price increase simply a linear function of weight? 

This project explores the pricing differences between 0.99-carat and 1.0-carat diamonds. It uses hypothesis testing, non-parametric resampling methods, and the critical importance of omitted variable bias.

## Technical Specifications
- **Language**: R
- **Key Libraries**: `tidyverse` (specifically `dplyr` and `ggplot2`), `rmarkdown`, `knitr`.
- **Methodology**: Welch's Two-Sample t-test, Randomization Tests, Bootstrapping, Exploratory Data Analysis (EDA).

## Methodology Implemented
The analysis was conducted in three logical phases to test the existence of the 1-carat premium:

1. **Standardized Pricing Formulation**: Diamond prices were standardized to control for weight. We isolated diamonds strictly between 0.99 and 1.0 carats.
2. **Parametric & Non-Parametric Testing**: We initially deployed a **Welch's Two-Sample t-test**. To robustly evaluate the hypothesis without relying on normal distribution assumptions, we constructed null distributions and estimated 95% confidence intervals using computationally intensive **Randomization Testing** and **Bootstrapping** (1,000 iterations each).
3. **Multivariate Confounding Analysis**: We plotted Boxplots to evaluate the relationships between price and Cut, Color, and Clarity (the "4 Cs" of diamonds) within the isolated 1-carat group.

## Key Findings & Conclusion
- **Visual vs. Statistical Significance**: While initial scatterplots and boxplots suggested a massive leap and higher variance in standardized prices for 1-carat diamonds, rigorous statistical testing (t-test p-value: 0.218, Bootstrap CI spanning zero) **failed to reject the null hypothesis**. 
- **Omitted Variable Bias**: The high variance masking the price premium is directly attributable to ignored confounding variables. When evaluating the 1-carat group in isolation, we found that **Clarity** and **Color** are incredibly powerful drivers of value (e.g., Flawless vs. Included). 
- **Conclusion**: A univariate analysis of weight vs. price masks the true drivers of diamond valuation. The "psychological threshold" premium exists but can only be accurately modeled by controlling for Cut, Color, and Clarity simultaneously (e.g., via Multiple Linear Regression or Random Forests).

## Installation & Usage

### Prerequisites
To run the analysis locally, you will need an installation of [R](https://cran.r-project.org/) and optionally an IDE like RStudio.

### Setup Instructions
1. **Clone the repository**:
   ```bash
   git clone https://github.com/yourusername/Diamond_Pricing_Analysis.git
   cd Diamond_Pricing_Analysis
   ```
2. **Install Dependencies**:
   Run the provided `install.R` script to download and attach the required libraries:
   ```bash
   Rscript install.R
   ```
3. **Run the Analysis**:
   Open `notebooks/diamond_pricing_analysis.Rmd` in RStudio and click "Knit" to generate the interactive HTML textbook, or execute the chunks manually.

