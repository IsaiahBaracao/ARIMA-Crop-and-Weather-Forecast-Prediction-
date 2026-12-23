# ARIMA-Crop-and-Weather-Forecast-Prediction-
For North Cotabato, South Cotabato, Sarangani and Sultan Kudarat, it charts crop and weather trends, checks how they correlate, and makes 10-year quarterly forecasts using ARIMA for weather and ARIMAX for crops. Results appear in graphs and a clickable map.

The whole structure is created in **R Programming**, using these functions:
**Statistical Modelling**
The program calls the function fit_arima(), which runs auto.arima…, seasonal = TRUE, ic = “aicc” for
every series to execute the models (Hyndman and Khandakar 2008). KPSS (Kwiatkowski-Philips-Schmidt-Shin)
test, evaluates whether the series is stationary, implying it has no trend (Kwiatkowski et al. 1992); if not, it decides
how many times to differ the series (the d in ARIMA). Seasonal strength test is then applied to examine whether the
quarterly seasonal pattern is strong enough to require seasonal differencing, (the D in ARIMA) (Wang, Smith, and
Hyndman 2006) . AICc then tries many combinations of model settings and retains the one with the lowest AICc,
which is necessary to avoid the model from overfitting (Hurvich and Tsai 1989).

**Correlational Analysis**
Pearson correlation test (Pearson 1895), runs cor.test() for every crop-weather pair at lags 0 to 4 quarters.
This produces the r, p-value and number of quarters in the correlation table, with significance at p < 0.05. This
produces the lag graph. Rolling correlation, roll_cor() function, calculates r inside a 20-quarter (5-year) moving
window. This analysis is descriptive with no p-value, thus showing only stability and not significance.

**Statistical Forecasting**
Forecasting was first implemented with hydrological data using ARIMA. Afterward, each crop is modeled
with ARIMAX, where standardised root zone soil wetness and precipitation are added as predictors (Hyndman and
Athanasopoulos 2021). This phase deployed Wald z-test to determine if each weather effect in the ARIMAX model
is significant; if the absolute z > 1,96, the effect is significant at the 5 % level. In AICc comparison, the program fits
a plain ARIMA weather and compares the AICc values for each crop. If ARIMAX has the lower AICc, the
weather_improves_fit column is true. Meanwhile, prediction intervals produce the shaded 80% and 95% bands
around the 2026-2035 forecasts (Hyndman and Athanasopoulos 2021).

**Time Series Cross-Validation**
Hold-out validation was used to observe weather as predictors. Actual data for the last two years
(2024-2025) were held out, and the models are fitted using data up to 2023, forecast 2024-2025, and the predictions
are compared using RSME, MAE (Hyndman and Koehler 2006), and sMAPE (Makridakis 1993). ARIMA and
ARIMAX were both tested to determine whether weather improves accuracy on unseen data.

This was used in a research project with the help of **Claude** and using **R Studio**.
I also sent a version that supports **VSCode**.
