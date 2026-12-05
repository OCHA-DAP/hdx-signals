# Seasonal rainfall forecasts

Signals are sent when the seasonal forecast points to an unusually dry or unusually wet upcoming rainy season in a country.

## Source

The data comes from the [ECMWF SEAS5 seasonal forecasts](https://cds.climate.copernicus.eu/datasets/seasonal-original-single-levels), which provide monthly precipitation forecasts up to seven months ahead. Forecasts are compared against the ERA5 reanalysis, which supplies the historical record from 1981 onward. Both are aggregated to first-level administrative boundaries (admin 1) using Common Operational Dataset (COD) boundaries.

A new SEAS5 forecast is issued every month. HDX Signals checks for a new issuance in the first days of each month. Signals start with the January 2026 issuance: earlier forecasts are not turned into signals.

## How signals are detected

Each admin unit is assessed for every forecast trimester (a three-month period, such as July-August-September) of the latest issuance. Dry and wet anomalies are assessed separately and then combined into a single signal.

An admin unit qualifies for a signal when all of the following hold:

- **Unusual forecast.** The forecast is at least a 1-in-5-year occurrence or rarer, compared with the forecasts the model produced for the same admin unit over 1981-2016. This is the return period of the forecast, calculated with Weibull plotting positions. It describes how unusual the forecast is, not the size of the rainfall deficit or surplus.
- **Skill.** The model has at least moderate skill in that admin unit: the detrended correlation between past forecasts and ERA5 observations is 0.3 or higher. Forecasts are bias-corrected by calendar month before comparison.
- **Rainy season.** The trimester is in the admin unit's rainy season, meaning it receives at least 25% of the admin unit's annual rainfall. See [How the rainy season is defined](#how-the-rainy-season-is-defined).

A signal is sent for a country when at least 50% of its admin units that are in their rainy season qualify. Only trimesters that are fully forecast are assessed, so signals look ahead rather than describe a season already underway.

Dry and wet are two directions of the same signal. A country receives at most one signal per issuance. If a country meets the threshold for several trimesters or in both directions, only one signal is sent: the shortest lead time, then the largest share of qualifying admin units, then dry before wet.

A new forecast is issued every month, so a country can receive a signal in consecutive months. The 180-day gap that other indicators leave between two signals for the same country does not apply.

When fewer than three admin units in a country are in season, a signal can still be sent but is marked as resting on very few admin units.

## How signals are shared

All countries with a signal in an issuance are shown on a world map at the top of the email, above the list of locations, coloured by the direction and the class of the average return period of the signal (under 5, 5–10, 10–30, 30+ years): orange for dry, blue for wet, darker for rarer forecasts. Monitored countries without a signal (forecast not unusual, low skill or off season) take the neutral grey of the class under 5 years, labelled "Under 5 or no signal" in the legend, and countries that are not monitored are white. The map uses the Equal Earth projection, so countries appear at their true relative size.

The email lists only the countries with a Humanitarian Response Plan. The signals for all countries are published on a [dedicated site](https://ocha-dap.github.io/hdx-signals/), which the email links to. Its front page has a menu to choose the forecast issuance, a world map of the countries with a signal in that issuance and a menu of those countries. Choosing a country in the menu or on the map opens a page with the signal of that country only.

## How the rainy season is defined

The rainy season is a seasonal calendar built for each admin unit from the ERA5 rainfall record. It is computed upstream, in the `ds-seas5-skill` pipeline, and delivered to HDX Signals as a flag on every admin unit and trimester (`in_season_flat`). HDX Signals does not recompute it.

1. **Monthly climatology.** For each admin unit, the mean daily rainfall (mm/day) is calculated for each of the 12 calendar months, averaging every ERA5 month of that calendar month over the whole record from 1981 to the present. This gives one typical value per calendar month, not a calendar for a specific year.
2. **Trimester share of annual rainfall.** For each of the 12 overlapping trimesters (JFM, FMA, MAM, AMJ, MJJ, JJA, JAS, ASO, SON, OND, NDJ, DJF), the share of the year's rainfall is:

   `share = 3 x (mean of the three monthly values) / (sum of the 12 monthly values)`

   A trimester that carries exactly its even 3/12 of the year has a share of 0.25.
3. **In season.** A trimester is in season for an admin unit when its share is at least 0.25, meaning its mean monthly rainfall is at least the annual monthly average ("above a flat climatology"). Admin units with fewer than 12 months of climatology cannot be classified and never qualify.

How this plays out in practice:

- The calendar is fixed per admin unit and does not change from one issuance to the next or with the forecast. It is only revised if the climatology is recalculated.
- Because trimesters overlap, several consecutive trimesters can be in season, and an admin unit with two rainy seasons can have two separate in-season periods.
- The country-level view is the set of its admin units in season. Admin units out of season for a trimester are left out of the share used for the 50% rule, so the dry half of a country does not dilute its rainy half. A trimester is off season for the whole country when none of its admin units is in season. Those trimesters are dashed on the chart and not assessed.
- Example: in the October 2026 issuance for Chile, Magallanes has a share of 0.275 for OND and is in season, while the other regions have shares between 0.11 and 0.25 and are not. Only Magallanes counts towards the OND share.
- The stricter 0.25 rule is used here. The ds-seas5-skill app and site use a more permissive 0.15 rule for what they show as "rainy", which is not used for signals.
- Admin units with nearly uniform rainfall through the year have trimester shares close to 0.25, so for them a small change in the climatology can change which trimesters count as in season.

## Interpreting signals

- The percentage in the signal is the share of in-season admin units that qualify, not the share of the country's area or population.
- Seasonal forecasts indicate shifts in the odds of a dry or wet season. They do not predict rainfall on specific days or the impact of the rainfall.
- The return period is capped at about 47 years, the length of the record used.
- The chart shows, for each trimester, the average return period of the anomaly across the in-season admin units with acceptable skill, in the same return period classes and colours as the world map. Return periods below 5 years take the neutral colour. The class comes from the rounded value printed on the bar. The first trimester meeting the signal threshold is ringed and is the one detailed in the map. Trimesters that are not assessed are empty dashed boxes, labelled "off season" or "no skilful admin unit in season".
- The map shows the admin units for the trimester of the signal by return period class (under 5, 5–10, 10–30, 30+ years), with the direction of the signal named at the end of the legend. Off-season admin units are white and in-season admin units with low skill are white with light hatching.
- Admin units smaller than one SEAS5 grid cell (about 0.4 degrees), mostly small island states, have no forecast and are not assessed.
- Countries differ in the number of admin units, so a 50% share is based on very different numbers of admin units across countries.

## Examples

TODO: add one dry and one wet example from a published signal.
