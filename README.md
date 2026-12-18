# An Analytical and Predictive Study of Fertility Trends in India

M.Sc. Statistics (Semester 3) project, Department of Statistics, Shivaji University, Kolhapur (2025-26).

**Authors:** Prajakta Sanjay Kadam, Ashwini Netaji Zambre
**Guide:** Dr. S. D. Pawar

## Overview
India's Total Fertility Rate (TFR) fell from about 5.2 in 1971 to about 2.0 in 2020, below the replacement level of 2.1. The decline has not been uniform across states. This project analyses TFR trends for All India and 15 major states (1971-2020), tests whether states differ significantly, and forecasts TFR for 2021-2030 with ARIMA models.

## Objectives
1. Examine year-wise trends in TFR for India, 1971-2020.
2. Identify regional disparities in fertility across states.
3. Forecast future TFR at national and state level using time series methods.

## Data
Secondary data, 1971-2020, for All India and Andhra Pradesh, Assam, Bihar, Gujarat, Haryana, Karnataka, Kerala, Madhya Pradesh, Maharashtra, Odisha, Punjab, Rajasthan, Tamil Nadu, Uttar Pradesh and West Bengal.

| Source | Used for |
|---|---|
| Sample Registration System (SRS) Compendium of India's Fertility and Mortality Indicators 1971-2013 | TFR, IMR, death rate |
| Census of India | Literacy rates |
| MoSPI Statistical Year Book | Demographic indicators |
| Reserve Bank of India publications | State-level indicators |
| PLFS reports | Socio-economic indicators |

Missing values were handled by interpolation. States with too many gaps were excluded from forecasting.

## Methodology
- **Descriptive statistics:** mean, median, min, max, SD; decadal % change in TFR
- **Trend analysis:** line charts of TFR by year, nationally and by state
- **Hypothesis test:** Kruskal-Wallis test for differences in median TFR across states
- **Association:** TFR vs female literacy, infant mortality rate (IMR) and death rate
- **Forecasting:** ARIMA(p,d,q) per state and for India, 2021-2030
  - Stationarity checked through differencing and ACF/PACF plots
  - Fit checked on train/test split (ME, RMSE, MAPE)
  - Residuals checked with the Ljung-Box test

## Key results

### Objective 1: National trend
| Statistic | TFR (India) |
|---|---|
| Mean | 3.49 |
| Median | 3.45 |
| Min / Max | 2.00 / 5.20 |
| SD | 0.93 |

- TFR fell in every decade. The largest fall was 2001-2010 (-22.58%), the smallest 1991-2000 (-13.88%).

![India TFR trend](images/india-tfr-trend.png)

### Objective 2: Regional disparities
- **Highest average TFR:** Uttar Pradesh (4.8), Bihar (4.3), Rajasthan (4.2), Madhya Pradesh (4.2)
- **Lowest average TFR:** Kerala (2.2), Tamil Nadu (2.4), West Bengal (2.5)
- **Most variable:** Haryana (SD 1.31). **Least variable:** Kerala (SD 0.69).
- Kruskal-Wallis test: p < 0.05, so median TFR differs significantly across states.
- TFR is strongly negatively correlated with female literacy and strongly positively correlated with IMR and death rate.

![State TFR boxplot](images/state-tfr-boxplot.png)

### Objective 3: Forecasts (ARIMA)
- India: ARIMA(0,1,0) with drift (-0.0653). Test RMSE 0.063, MAPE 2.65%. Ljung-Box p = 0.322, so no residual autocorrelation.
- Forecast TFR for India falls from 1.8 (2021) to 1.3 (2030, 95% CI 1.1-1.5).
- Bihar: ARIMA(0,1,0) drift -0.0692, forecast 2.3 in 2030 (95% CI 1.3-3.3).
- By 2030, Bihar, Uttar Pradesh and Madhya Pradesh are projected to stay highest. Kerala, Tamil Nadu and Maharashtra stay lowest.

| State | Selected model |
|---|---|
| India | ARIMA(0,1,0) |
| Andhra Pradesh | ARIMA(0,1,3) |
| Assam | ARIMA(0,1,1) |
| Gujarat | ARIMA(1,2,2) |
| Haryana | ARIMA(0,1,0) |
| Karnataka | ARIMA(0,1,0) |
| Kerala | ARIMA(3,2,0) |
| Madhya Pradesh | ARIMA(2,1,0) |
| Maharashtra | ARIMA(0,1,0) |
| Odisha | ARIMA(0,1,1) |
| Punjab | ARIMA(2,1,2) |
| Rajasthan | ARIMA(0,1,0) |
| Tamil Nadu | ARIMA(0,1,0) |
| Uttar Pradesh | ARIMA(0,1,1) |
| West Bengal | ARIMA(2,1,2) |
| Bihar | ARIMA(0,1,0) |

![India ARIMA forecast](images/india-arima-forecast.png)

## Conclusion
- India has moved from high fertility to below-replacement fertility over five decades.
- The decline is steady but uneven. Southern and western states transitioned early. Bihar, Uttar Pradesh, Rajasthan and Madhya Pradesh lag behind.
- Education and health improvements go together with lower fertility.
- Forecasts suggest continued decline, with northern and central states staying above replacement level through 2030.

## Repository structure
```
├── README.md
├── Project_Report.pdf      # full report
├── data/                   # TFR dataset (add)
├── code/                   # R / Python scripts (add)
└── images/                 # figures used in this README
```

## Tools
Add the software you used here (for example R with the `forecast` package, Excel).

## Limitations
- Forecasts are short-term and rely only on each series' own history, with no covariates.
- Some state series had gaps filled by interpolation.

## Acknowledgement
Dr. S. D. Pawar, Prof. Dr. S. B. Mahadik (HoD) and the Department of Statistics, Shivaji University, Kolhapur. Data from Census of India, MoSPI, SRS, PLFS and RBI.
