
# Investor Attention and Asymmetric VN-Index Returns

**An Empirical Study Using Google Trends and R (2022–2026)**

**R | Financial Econometrics | Google Trends | OLS | Newey-West HAC**

## Project Overview

This research investigates whether negative VN-Index returns are associated with stronger online investor attention than positive returns of comparable magnitude.

Building on Reyes (2019) and Da, Engelberg, and Gao (2011), the study extends the investor attention literature by examining return asymmetry across market volatility regimes in Vietnam.

The analysis uses **242 weekly observations from February 2022 to October 2026**.

### Research Questions

- RQ1: Is investor attention more sensitive to negative returns?
- RQ2: Does this asymmetry increase during high-volatility weeks?

The study investigates contemporaneous relationships, not causality or out-of-sample forecasting.

## Data

| Variable | Description |
|---|---|
| GT | Google Trends search interest (0–100) |
| AGT | Current GT minus average GT over the previous four weeks |
| R_VNI | Weekly logarithmic VN-Index return (%) |
| UP | Positive return magnitude |
| DOWN | Negative return magnitude |
| Shock | 1 when absolute weekly return is at least 3% |
| AGT_lag1 | Previous-week abnormal attention |
| VOL | Weekly realized volatility proxy |

**Sources:** Google Trends and VNDIRECT.

The main dataset contains 242 weekly observations. Five Google Trends keywords are examined.

## Methodology

Three OLS models are estimated:

**M1 — Baseline Model**

AGT is regressed on signed VN-Index returns and lagged AGT.

**M2 — Asymmetric Return Model**

Positive and negative return magnitudes are separated to compare attention sensitivity.

**M3 — Volatility-Regime Interaction Model**

Interaction terms examine whether asymmetry changes during high-volatility weeks.

### Statistical Techniques

- OLS regression
- Newey-West HAC standard errors
- Wald hypothesis tests
- Augmented Dickey-Fuller stationarity tests
- Breusch-Pagan and Breusch-Godfrey diagnostics
- Variance Inflation Factor
- Extreme-observation sensitivity analysis
- Alternative HAC lags and volatility thresholds
- Alternative Google Trends proxies
- Holm multiple-testing correction

## Key Findings

| Finding | Estimate | Two-sided p-value |
|---|---:|---:|
| Full-sample asymmetry | 0.8165 | 0.0090 |
| Normal-regime asymmetry | -0.7850 | Not significant |
| High-volatility asymmetry | 1.4203 | Significant |
| Increase in asymmetry across regimes | 2.2053 | 0.0046 |

### Main Insight

**Investor attention asymmetry is more pronounced during high-volatility market conditions.**

The full-sample asymmetry result becomes weaker when extreme observations are excluded or realized volatility is controlled for.

By contrast, the increase in asymmetry across volatility regimes remains significant under several robustness checks.

These findings represent contemporaneous statistical associations, not causal effects or validated trading signals.

## Research Visualizations

### Google Trends Search Interest

![Google Trends](figures/Hinh_BDX_1_GT.png)

### Abnormal Investor Attention

![Abnormal Attention](figures/Hinh_BDX_2_AGT.png)

### Weekly VN-Index Returns

![VN-Index Returns](figures/Hinh_BDX_3_R_VNI.png)

### Attention Across Market Regimes

![Market Regimes](figures/Hinh_BDX_Shock_Boxplot.png)

### Estimated Asymmetric Response

![Estimated Response](figures/Hinh_BDX_Shock_Phan_ung.png)

### HAC Confidence Intervals

![HAC Confidence Intervals](figures/Hinh_BDX_Shock_CI.png)

## Repository Structure

```text
vnindex-investor-attention-analysis/
|-- README.md
|-- K244141620_Code.R
|-- GT_chung_khoan_raw.csv
|-- GT_co_phieu_raw.csv
|-- GT_thi_truong_raw.csv
|-- GT_chung_khoan_hom_nay_raw.csv
|-- GT_VNIndex_raw.csv
|-- VNINDEX_daily_raw.csv
|-- figures/
|-- results/
```

## Reproducibility

### Required R Packages

```r
install.packages(c(
  "ggplot2", "lmtest", "sandwich",
  "car", "tseries", "jsonlite"
))
```

### Run the Analysis

Clone this repository, open RStudio, and set the working directory to the repository root.

```r
source("K244141620_Code.R")
```

The R script can retrieve VN-Index prices from VNDIRECT or use the historical CSV backup.

The input CSV files must remain in the same working directory as expected by the original script.

Results and figures are exported to `Ket_qua_final` or a timestamped output directory.

## Research Limitations

- Google Trends measures relative search interest.
- Search activity does not uniquely identify retail investors.
- Contemporaneous associations do not establish causality.
- The 3% volatility threshold is a research classification rule.
- Some findings are sensitive to model specification and extreme observations.
- Out-of-sample predictive performance has not been established.

## References

1. Reyes, T. (2019). Negativity bias in attention allocation: Retail investors’ reaction to stock returns. *International Review of Finance*, 19(1), 155–189.
2. Da, Z., Engelberg, J., & Gao, P. (2011). In search of attention. *The Journal of Finance*, 66(5), 1461–1499.
3. Newey, W. K., & West, K. D. (1987). A simple, positive semi-definite, heteroskedasticity and autocorrelation consistent covariance matrix. *Econometrica*, 55(3), 703–708.

## Author

**Quynh Huong Nguyen**

Financial Technology | University of Economics and Law (UEL), VNU-HCM

**Research Interests:** Financial Econometrics, Financial Data Analytics, Quantitative Finance, Risk Management

---

*Academic research project. Not investment advice.*

