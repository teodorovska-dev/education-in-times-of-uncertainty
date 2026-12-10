# EDUCATION IN TIMES OF UNCERTAINTY

### Seasonality, Crisis-Era Changes, and Forecastability of Educational Search Interest in Ukraine

**R · Time Series Analysis · Robust STL Decomposition · Statistical Forecasting · Advanced Data Visualization**

How does educational search interest evolve during periods of uncertainty? Which educational pathways follow predictable seasonal cycles, and which are driven by irregular fluctuations? Can historical patterns reliably predict future search behavior when the underlying temporal structure changes?

This project investigates these questions through a comprehensive time series analysis of educational search interest in Ukraine, combining exploratory visualization, temporal dependence analysis, robust decomposition, crisis-era comparisons, and historical forecasting.

---

## Dataset

**Source:** [Google Trends - Educational Search Interest in Ukraine (2014–2026)](https://trends.google.com/trends/explore?date=2014-01-01%202026-11-30&geo=UA&q=%D0%BC%D0%B0%D0%B3%D1%96%D1%81%D1%82%D1%80%D0%B0%D1%82%D1%83%D1%80%D0%B0,%D0%B0%D1%81%D0%BF%D1%96%D1%80%D0%B0%D0%BD%D1%82%D1%83%D1%80%D0%B0,%D1%81%D1%82%D0%B0%D0%B6%D1%83%D0%B2%D0%B0%D0%BD%D0%BD%D1%8F,%D0%BA%D1%83%D1%80%D1%81%D0%B8%20%D0%BF%D1%96%D0%B4%D0%B2%D0%B8%D1%89%D0%B5%D0%BD%D0%BD%D1%8F%20%D0%BA%D0%B2%D0%B0%D0%BB%D1%96%D1%84%D1%96%D0%BA%D0%B0%D1%86%D1%96%D1%97,Erasmus&hl=uk) 

The dataset contains monthly relative search interest indices for five educational pathways in Ukraine, retrieved jointly under identical geographical and temporal settings.

| **Analytical characteristic** | **Value** |
|---|---:|
| Observation period | January 2014 – November 2026 |
| Geographical coverage | Ukraine |
| Observation frequency | Monthly |
| Educational pathways | 5 |
| Monthly observations per series | 155 |
| Total search interest observations | 775 |
| Missing observations | 0 |
| Duplicate dates | 0 |
| Measurement scale | 0–100 |
| Analytical visualizations | 12 |
| Individual figures | 20 |

The analysis includes five educational search terms:

- **Master's Degree** — магістратура
- **PhD Studies** — аспірантура
- **Internships** — стажування
- **Professional Development** — курси підвищення кваліфікації
- **Erasmus** — Erasmus

All five time series share a common normalization basis, enabling comparative analysis of relative search interest.

Google Trends indices represent relative search popularity rather than absolute search volumes, educational participation, or enrollment statistics.

---

## Research Objectives

- Investigate the long-term evolution of educational search interest across five educational pathways.
- Identify unusual monthly fluctuations and distinguish them from typical seasonal movements.
- Examine changes in the collective composition of educational search interest.
- Identify recurring calendar-month patterns and long-term growth trajectories.
- Investigate temporal dependence using ACF, PACF, and selected Lag Plots.
- Separate trend, seasonal, and irregular components using robust STL decomposition.
- Compare educational search interest across balanced pre-crisis and crisis-era periods.
- Assess the sensitivity of PhD Studies results to exceptional historical observations.
- Evaluate forecasting performance across different prediction horizons.
- Examine whether forecasting models selected for original observations remain suitable for their estimated trend components.

---

## Analytical Methodology

### Data Preparation and Validation

The preprocessing workflow includes CSV import, variable standardization, chronological ordering, numerical validation, missing-value assessment, duplicate detection, and verification of monthly continuity.

All 775 search interest observations were retained. No imputation, interpolation, or duplicate removal was required.

Zero-valued observations and exceptional historical fluctuations were preserved to avoid eliminating potentially meaningful analytical information.

The validated dataset was organized into wide and long formats to support consistent statistical calculations and visualization.

### Volatility and Unusual Changes

Monthly volatility is examined through changes between consecutive observations.

To distinguish unusual fluctuations from typical seasonal movements, monthly changes are compared with their corresponding calendar-month medians.

A robust scale based on the Median Absolute Deviation (MAD) is used to standardize the resulting deviations. Observations with an absolute standardized value of at least 3.5 are flagged.

These flags represent exploratory signals rather than formal evidence of structural breaks.

### Seasonal and Long-Term Analysis

Typical seasonal behavior is estimated using median monthly percentage deviations from corresponding annual means across twelve complete calendar years.

Long-term development is examined using centered 2 × 12 moving averages, normalized relative to each educational pathway's 2014 annual mean.

A base-2 logarithmic scale facilitates comparisons of proportional growth across series with different initial magnitudes.

### Temporal Dependence

Autocorrelation and partial autocorrelation functions are evaluated across lags from 1 to 36 months.

Representative lags are selected according to the observed dependence structure rather than a predetermined uniform set.

The subsequent Lag Plot analysis combines:

- Pearson correlation.
- Autocorrelation (ACF).
- Partial autocorrelation (PACF).
- Frequency-weighted observation pairs.
- Diagonal equality references.

This framework distinguishes annual recurrence, short-term persistence, intermediate dependence, and the weakening of historical relationships.

### Robust STL Decomposition

Robust additive Seasonal-Trend Decomposition using LOESS separates each time series into three components:

- **Trend:** underlying long-term development.
- **Seasonality:** recurring calendar-related fluctuations.
- **Remainder:** variation not captured by the systematic components.

The relative importance of trend and seasonality is evaluated using trend strength F(T) and seasonal strength F(S), both ranging from zero to one.

Robust estimation reduces the influence of exceptional observations without removing them from the original dataset.

### Crisis-Era Comparisons

Educational search interest is compared across balanced observation windows surrounding two major historical periods.

| **Historical context** | **Reference period** | **Comparison period** | **Months per window** |
|---|---|---|---:|
| COVID-19 pandemic | Mar 2019 – Feb 2020 | Jun 2020 – May 2021 | 12 |
| Full-scale invasion | Feb 2018 – Jan 2022 | Jun 2022 – May 2026 | 48 |

Transitional months are excluded from both comparisons.

Equal window lengths and complete annual cycles preserve seasonal comparability within each historical context.

An additional sensitivity analysis evaluates whether the substantial increase in PhD Studies search interest persists after excluding May observations from both invasion-era comparison windows.

### Forecasting Models

Four forecasting methods are considered:

| **Model** | **Forecasting principle** |
|---|---|
| Naive | Repeats the most recent observation |
| Seasonal Naive | Repeats observations from the preceding annual cycle |
| ETS | Exponential smoothing of level, trend, and seasonality where appropriate |
| Auto ARIMA | Automatic selection of autoregressive integrated moving average model specifications |

Model selection is performed independently for each educational pathway and forecasting horizon using historical validation MAE.

### Chronological Forecast Validation

The forecasting framework separates model selection, rolling-origin evaluation, and final holdout testing.

| **Analytical stage** | **Evaluation framework** |
|---|---|
| Model selection | Historical validation through November 2023 |
| Rolling-origin evaluation | November 2024 – November 2025 |
| Forecasting horizons | 1, 3, and 12 months |
| Fixed forecast origin | November 2025 |
| Final holdout period | December 2025 – November 2026 |
| Original series training window | 143 months |
| Sequential trend training window | 36 months |

The final holdout observations are excluded from model selection.

All twelve fixed-origin forecasts are generated without subsequent updates using holdout observations.

### Sequential Trend Forecasting

To prevent information leakage, trend estimates used for forecasting are constructed through sequential robust STL decomposition.

For each observation month, decomposition is performed using only the information available up to that date. The final trend estimate is retained, forming a chronological sequence of endpoint estimates.

Model families selected for the original time series are refitted using the most recent thirty-six sequential trend estimates.

This experiment investigates model transferability rather than independently optimizing forecasting methods for the trend components.

### Forecast Accuracy and Uncertainty

Forecasting performance is evaluated using complementary measures:

- **MAE:** Mean Absolute Error in Google Trends index units.
- **MASE:** Mean Absolute Scaled Error relative to a historical Seasonal Naive error scale.
- **SKILL:** percentage reduction in MAE relative to a benchmark evaluated on the same holdout observations.
- **PI80:** empirical coverage of the nominal 80% prediction interval.
- **PI95:** empirical coverage of the nominal 95% prediction interval.

Seasonal Naive is used as the benchmark for original time series forecasts, while Flat Trend serves as the benchmark for sequential STL trend forecasts.

Positive SKILL indicates improvement over the benchmark, negative SKILL indicates inferior performance, and zero indicates equivalent accuracy.

---

## Visualizations

The project implements twelve complementary analytical visualizations, presented through twenty individual figures with a consistent editorial visual identity.

### 01 — Five Paths. Different Futures.

**Multi-Panel Line Chart**

Examines the historical evolution of educational search interest across the five educational pathways.

Individual trajectories reveal recurring fluctuations, long-term development, exceptional peaks, and changes surrounding major historical events.

### 02 — When Stability Breaks.

**Waterfall Chart — Floating Bar Implementation**

Investigates monthly rises, falls, and departures from typical seasonal behavior.

Floating bars represent changes between consecutive observations, while additional markers identify unusually large deviations according to a robust statistical criterion.

### 03 — The Shifting Landscape.

**Streamgraph**

Examines the collective development of educational search interest across 51 complete calendar quarters.

Band thickness represents quarterly mean search interest, revealing changes in the relative prominence of individual educational pathways within the selected comparison.

### 04 — The Hidden Calendar.

**Seasonal Heatmap**

Identifies recurring calendar-month patterns using median percentage deviations from annual means.

The visualization distinguishes typical seasonal behavior from exceptional historical fluctuations.

### 05 — Beneath the Fluctuations.

**Normalized Long-Term Trend Chart**

Examines underlying long-term development using centered 2 × 12 moving averages and a common proportional reference framework.

Trend multipliers quantify growth or decline relative to each educational pathway's 2014 annual mean.

### 06 — The Memory of Time.

**ACF and PACF Lollipop Charts**

Investigates temporal dependence across 36 monthly lags.

The combined analysis distinguishes short-term persistence, annual recurrence, and additional dependence associated with individual lags.

### 07 — Does the Past Predict the Present?

**Frequency-Weighted Lag Plots**

Examines representative temporal relationships for Master's Degree, PhD Studies, and Internships.

Selected lags reflect the dependence structures identified in the preceding ACF and PACF analysis.

Three complementary figures illustrate annual recurrence, short-term persistence, and gradual dependence decay.

### 08 — Anatomy of Change.

**Robust STL Decomposition**

Separates all five time series into trend, seasonal, and remainder components.

Three complementary figures reveal differences in systematic temporal structure, evolving seasonal amplitude, and exceptional irregular fluctuations.

### 09 — Education Under Pressure.

**Diverging Horizontal Bar Chart and Sensitivity Analysis**

Compares average educational search interest across balanced COVID-19 and full-scale invasion observation windows.

An additional sensitivity analysis investigates the influence of May observations on the substantial increase in PhD Studies search interest.

### 10 — The Limits of Predictability.

**Forecast Validation Heatmap**

Evaluates forecasting performance across one-month, three-month, and twelve-month horizons.

Each cell presents the selected forecasting model and its rolling-origin MASE, revealing differences in historical predictability.

### 11 — Forecast Meets Reality.

**Historical Forecasts with Prediction Intervals**

Evaluates selected models against twelve previously withheld monthly observations.

Three complementary figures compare observed search interest, point forecasts, benchmark-relative performance, and prediction uncertainty.

### 12 — Can We Predict the Trend?

**Historical Forecasting of Sequential STL Trends**

Investigates whether forecasting models selected for original observations remain suitable for estimated trend components.

The resulting forecasts are compared with sequential STL estimates and evaluated against a constant-level Flat Trend benchmark.

---

## Key Findings

### Educational pathways follow distinct long-term trajectories

All five educational pathways exceed their respective 2014 baseline levels by May 2026.

| **Educational pathway** | **Latest trend multiplier** | **Relative growth** |
|---|---:|---:|
| Master's Degree | 6.73× | +573% |
| PhD Studies | 3.87× | +287% |
| Internships | 1.36× | +36% |
| Professional Development | 6.94× | +594% |
| Erasmus | 1.56× | +56% |

Professional Development and Master's Degree exhibit the strongest sustained relative growth.

PhD Studies demonstrate exceptional temporary expansion, while Erasmus experiences a reversal of its earlier downward trajectory.

### Volatility is concentrated in two educational pathways

Master's Degree and PhD Studies account for all 33 unusual monthly changes identified by the robust flagging procedure.

Master's Degree contains 21 flagged changes, while PhD Studies contains 12.

No observations exceed the adopted flagging threshold for Internships, Professional Development, or Erasmus.

### Educational search interest follows different seasonal calendars

Master's Degree exhibits a pronounced summer concentration, reaching a typical July deviation of **+227%** relative to the annual mean.

Professional Development follows an approximately contrasting pattern, with a July deviation of **−58%** and increased search interest during autumn.

Despite the exceptional PhD Studies peak in May 2024, May remains a typically below-average month, with a median deviation of −25%.

### Trend strength and seasonal strength describe different structures

| **Educational pathway** | **Trend strength** | **Seasonal strength** |
|---|---:|---:|
| Master's Degree | 0.68 | **0.86** |
| PhD Studies | 0.33 | 0.05 |
| Internships | 0.59 | 0.22 |
| Professional Development | **0.93** | 0.78 |
| Erasmus | 0.72 | 0.27 |

Master's Degree exhibits the strongest seasonal component, while Professional Development demonstrates the strongest trend component.

PhD Studies possess the weakest systematic components relative to irregular variation.

### Historical dependence does not follow a universal pattern

Master's Degree exhibits pronounced annual recurrence, with Pearson correlations of **0.88 at lag 12** and **0.83 at lag 24**.

PhD Studies demonstrate strong short-term dependence, with a first-lag correlation of 0.82.

Internships retain moderate dependence at intermediate lags before the relationship gradually weakens.

These results demonstrate that temporal dependence must be interpreted individually for each educational pathway.

### Crisis-era changes are heterogeneous

| **Educational pathway** | **COVID-19 period** | **Full-scale invasion period** |
|---|---:|---:|
| Master's Degree | +16.9% | +98.4% |
| PhD Studies | +9.1% | +498.5% |
| Internships | −11.7% | +24.9% |
| Professional Development | +120.4% | +75.8% |
| Erasmus | −22.6% | +45.4% |

Professional Development records the largest increase during the selected pandemic comparison period.

Average search interest increases across all five educational pathways during the extended invasion-era comparison.

These percentages represent descriptive historical changes rather than established causal effects.

---

## Sensitivity Analysis

### PhD Studies — Influence of May Observations

The invasion-era comparison is repeated after excluding May observations from both forty-eight-month windows.

| **Analytical characteristic** | **All months** | **Excluding May** |
|---|---:|---:|
| Observations per window | 48 | 44 |
| Relative increase | +498.5% | +434.9% |
| Crisis-era / reference mean | 5.99× | 5.35× |

Excluding May reduces the estimated increase by **63.6 percentage points**.

Nevertheless, substantial growth remains visible, demonstrating that the elevated average search interest cannot be attributed exclusively to the exceptional May 2024 peak.

The difference between the estimates should not be interpreted as the isolated contribution of that single observation, since all May observations are excluded simultaneously.

---

## Forecasting Results

### Rolling-Origin Forecast Evaluation

Forecasting performance differs considerably across educational pathways and prediction horizons.

| **Educational pathway** | **1-month MASE** | **3-month MASE** | **12-month MASE** |
|---|---:|---:|---:|
| Master's Degree | 1.85 | 1.59 | 0.75 |
| PhD Studies | 2.45 | 3.39 | 17.52 |
| Internships | 0.997 | 1.13 | 1.32 |
| Professional Development | 0.56 | 0.50 | 0.69 |
| Erasmus | 1.46 | 2.01 | 3.84 |

Professional Development demonstrates the most consistently favorable forecasting performance.

PhD Studies and Erasmus exhibit substantial forecasting difficulties, particularly at longer horizons.

The results demonstrate that greater model complexity and shorter forecasting horizons do not universally guarantee greater accuracy.

### Historical Forecasting — Original Time Series

**Holdout period:** December 2025 – November 2026.

**Reference benchmark:** Seasonal Naive.

| **Educational pathway** | **Model** | **MAE** | **MASE** | **SKILL** | **PI80** | **PI95** |
|---|---|---:|---:|---:|---:|---:|
| Master's Degree | Auto ARIMA | 4.61 | 0.948 | −31.6% | 11/12 | 12/12 |
| PhD Studies | Seasonal Naive | 2.83 | 0.535 | 0.0% | 12/12 | 12/12 |
| Internships | ETS | 0.62 | 0.486 | +50.5% | 11/12 | 12/12 |
| Professional Development | Seasonal Naive | 1.00 | 0.649 | 0.0% | 11/12 | 12/12 |
| Erasmus | Seasonal Naive | 2.25 | 3.930 | 0.0% | 3/12 | 3/12 |

Although four educational pathways achieve MASE values below one, only ETS applied to Internships outperforms Seasonal Naive on the same holdout observations.

The ETS model reduces mean absolute forecasting error by **50.5%**.

For Master's Degree, reproducing the principal annual pattern does not guarantee greater numerical accuracy than the seasonal benchmark.

### Historical Forecasting — Sequential STL Trends

**Holdout period:** December 2025 – November 2026.

**Reference benchmark:** Flat Trend.

| **Educational pathway** | **Model** | **MAE** | **FLAT MAE** | **SKILL** | **PI80** | **PI95** |
|---|---|---:|---:|---:|---:|---:|
| Master's Degree | Auto ARIMA | 1.23 | 1.23 | 0.0% | 12/12 | 12/12 |
| PhD Studies | Seasonal Naive | 11.46 | 2.76 | −315.5% | 11/12 | 12/12 |
| Internships | ETS | 0.45 | 0.45 | 0.0% | 12/12 | 12/12 |
| Professional Development | Seasonal Naive | 0.57 | 0.58 | +2.2% | 12/12 | 12/12 |
| Erasmus | Seasonal Naive | 2.97 | 0.61 | −391.1% | 1/12 | 2/12 |

Only Professional Development outperforms Flat Trend, achieving a marginal improvement of **2.2%**.

Master's Degree and Internships achieve equivalent performance at the reported precision, while PhD Studies and Erasmus perform substantially worse.

SKILL values are calculated using unrounded forecast errors.

The experiment demonstrates that separating seasonal and irregular components does not automatically improve forecastability when previously selected forecasting methods are transferred to estimated trend components.

---

## Research Limitations

The findings are based on relative Google Trends indices rather than actual educational participation, enrollment statistics, or absolute search volumes.

The crisis-era comparisons describe changes across selected historical windows and do not establish causal relationships or formally identify structural breaks.

Autocorrelation analysis is performed on the original time series. Long-term trends and exceptional observations may therefore influence the estimated dependence structure.

Forecasting results characterize specific historical evaluation periods and cannot guarantee equivalent performance under future conditions.

The original-series and trend forecasting experiments differ in their forecasting targets, estimation windows, and reference benchmarks. Their accuracy indicators should not be interpreted as directly comparable measures of improvement resulting exclusively from decomposition.

The forecasting methods applied to sequential STL trends were inherited from original-series validation rather than independently optimized for the trend components.

Empirical prediction interval coverage is based on twelve holdout observations and represents a descriptive assessment rather than formal evidence of interval calibration.

---

## How to Run

### 1. Install the required software

- R
- RStudio

The implementation uses packages including `readr`, `dplyr`, `tidyr`, `ggplot2`, `patchwork`, `grid`, and `forecast`.

Install the required packages before executing the analytical workflow.

### 2. Obtain the dataset

Retrieve the monthly Google Trends data using the following configuration:

- **Geography:** Ukraine.
- **Period:** January 1, 2014 – November 30, 2026.
- **Search terms:** магістратура, аспірантура, стажування, курси підвищення кваліфікації, Erasmus.

All five search terms must be retrieved jointly to preserve their common normalization basis.

Export the results in CSV format and place the file at the input path specified in the R script.

Google Trends data may vary between downloads due to sampling and platform updates. Exact reproduction requires the original CSV used in the study.

### 3. Run the analysis

Open the project directory in RStudio and execute the complete `education_analysis.R` script sequentially, or run:

`source("education_analysis.R", encoding = "UTF-8")`

The workflow consists of thirteen sequential stages, beginning with data preparation and concluding with historical trend forecasting.

### 4. Explore the results

The analytical workflow generates:

- Standardized and validated educational search interest datasets.
- Intermediate analytical tables and statistical summaries.
- Seasonal and long-term trend estimates.
- Decomposition and temporal dependence results.
- Forecasting model configurations.
- Forecast accuracy and prediction interval coverage results.
- Twenty high-resolution figures representing twelve analytical visualizations.

The standardized analytical dataset is saved as `data/processed/education_wide.csv`.

---

## Repository Contents

- `education_analysis.R` — Complete analytical workflow, data preparation, statistical analysis, decomposition, forecasting, and visualization implementation.
- `README.md` — Project overview, analytical methodology, key findings, forecasting results, and reproduction instructions.

---

## Technologies and Methods

**Programming:** R · Base R · RStudio

**Data Processing:** Data Cleaning · Validation · Wide and Long Format Transformation · Temporal Aggregation

**Statistical Methods:** Descriptive Statistics · Median Absolute Deviation · Moving Averages · Pearson Correlation · ACF · PACF · Robust STL · Sensitivity Analysis

**Forecasting:** Naive · Seasonal Naive · ETS · Auto ARIMA · Rolling-Origin Validation · Fixed-Origin Forecasting · Sequential Trend Estimation · MAE · MASE · Forecast Skill · Prediction Intervals

**Visualization:** Line Chart · Waterfall Chart · Streamgraph · Heatmap · Logarithmic Trend Chart · Lollipop Chart · Lag Plots · STL Decomposition · Diverging Bar Chart · Forecast Visualization

---

## Academic Context

Laboratory Work No. 4  
Data Analysis and Visualization Tools  
Department of Applied Mathematics  
Lviv Polytechnic National University, 2026

**Author:** Anastasiia Teodorovska

---

*The past reveals patterns, but it does not promise their continuation. Understanding educational search interest in times of uncertainty requires examining not only how trends emerge, but also where predictability ends.*
