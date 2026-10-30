# Seasonal rainfall forecasts

Signals are sent when the seasonal forecast points to an unusually dry or unusually wet upcoming rainy season in a country.

## Source

The data comes from the [ECMWF SEAS5 seasonal forecasts](https://cds.climate.copernicus.eu/datasets/seasonal-original-single-levels), which provide monthly precipitation forecasts up to seven months ahead. Forecasts are compared against the ERA5 reanalysis, which supplies the historical record from 1981 onward. Both are aggregated to first-level administrative boundaries (admin 1) using Common Operational Dataset (COD) boundaries.

A new SEAS5 forecast is issued every month. HDX Signals checks for a new issuance in the first days of each month.

## How signals are detected

Each admin 1 area is assessed for every forecast trimester (a three-month period, such as July-August-September) of the latest issuance. Dry and wet anomalies are assessed separately.

An admin 1 area qualifies for a signal when all of the following hold:

- **Unusual forecast.** The forecast is at least a 1-in-5-year occurrence or rarer, compared with the forecasts the model produced for the same area over 1981-2016. This is the return period of the forecast, calculated with Weibull plotting positions. It describes how unusual the forecast is, not the size of the rainfall deficit or surplus.
- **Skill.** The model has at least moderate skill in that area: the detrended correlation between past forecasts and ERA5 observations is 0.3 or higher. Forecasts are bias-corrected by calendar month before comparison.
- **Rainy season.** The trimester is in the area's rainy season, meaning it receives at least 25% of the area's annual rainfall.

A signal is sent for a country when at least 50% of its admin 1 areas that are in their rainy season qualify. Only trimesters that are fully forecast are assessed, so signals look ahead rather than describe a season already underway.

Dry and wet signals are two directions of the same indicator and are evaluated independently. A country receives at most one dry and one wet signal per issuance. If a country meets the threshold for several trimesters in the same direction, only one signal is sent: the shortest lead time, then the largest share of qualifying areas. A country is unlikely to meet the threshold in both directions in the same issuance, but if it does, both signals are sent.

When fewer than three admin 1 areas in a country are in season, a signal can still be sent but is marked as resting on very few areas.

## Interpreting signals

- The percentage in the signal is the share of in-season admin 1 areas that qualify, not the share of the country's area or population.
- Seasonal forecasts indicate shifts in the odds of a dry or wet season. They do not predict rainfall on specific days or the impact of the rainfall.
- The return period is capped at about 47 years, the length of the record used.
- The chart shows, for each trimester, the forecast and historical average rainfall in millimetres, averaged across the in-season admin 1 areas, with the average return period of the anomaly across those areas. Trimesters that are off season for the whole country are striped and not assessed.
- Admin 1 areas smaller than one SEAS5 grid cell (about 0.4 degrees), mostly small island states, have no forecast and are not assessed.
- Countries differ in the number of admin 1 areas, so a 50% share is based on very different numbers of areas across countries.

## Examples

TODO: add one dry and one wet example from a published signal.
