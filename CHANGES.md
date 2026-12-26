# Changes
## 0.7.0.9 (18 December 2026)
- The `lint` workflow no longer receives any secret or `HS_*` variable (#235). `{box.linters}` loads the modules it lints, and two of them needed credentials when loaded; both now only need them inside their functions.
- `check_existing_signals()` lists the files on Azure and reads `output/signals.parquet` when it is called instead of when `src/signals/check_existing_signals.R` is loaded, and not at all when `HS_DRY_RUN` is `TRUE`. Added tests in `src/signals/__tests__/test-check_existing_signals.R`.
- `acled_conflict` reads `ACLED_USERNAME` and `ACLED_PASSWORD` when it downloads the data instead of when `raw_conflict.R` is loaded. `ENVIRONMENT.md` and the docstring of `raw()` name these two variables instead of `ACLED_EMAIL_ADDRESS` and `ACLED_ACCESS_KEY`, which the code does not use.
## 0.7.0.8 (18 December 2026)
- The `Test HDX Signals` workflow runs every test folder in the repository. The tests of `src/signals`, `src/pages` and the `seas5_anomaly` indicator existed but were not run on pull requests. It now loads the `__tests__` module of each folder instead of running its `__init__.R`, which for an indicator generates signals; `TESTING.md` describes it (#110).
- `caption()` reads `input/indicator_mapping.parquet` and `input/locations_metadata.parquet` on the first call that needs them, cached, instead of when `src/images/plots/caption.R` is loaded, so modules that import it can be loaded and tested without Azure credentials.
- `python_setup.R` loads `azure_script.py` from a path relative to the module instead of the working directory, which `{testthat}` changes while running tests.
- `src/email/README.md` explains the `_archive` and `_email` campaigns created for every signal and how they differ from the `ARCHIVE` triage command (#311).
- The docstrings of `custom_segmentation.R` explain when recipients are found by interest or by tag, and how `HS_DRY_RUN` restricts them to contacts with the `hdx-signals-test` tag (#258). The archive segment ID in the `mc_archive_segment()` docstring is corrected to 25085. No change in behaviour.
## 0.7.0.7 (17 December 2026)
- `update_az_file()` no longer connects to the Azure container when `HS_LOCAL` is `TRUE`, so a local run does not need the `DSCI_AZ_BLOB_*` keys to write a file (#257).
- `read_az_file()` and `update_az_file()` silence the AzureStor progress bar with the `azure_storage_progress_bar` option instead of wrapping the transfer in `capture.output()` (#281).
## 0.7.0.6 (14 December 2026)
- When the alert trimester of `seas5_anomaly` fires both dry and wet, half of the assessed admin units qualifying each way, the alert covers both directions instead of only the one it reports, dry on a tie (Guyana, December 2026 issuance). `alert_seas5_anomaly$alert_signals()` gives the signals of the alert trimester, one per direction. Alerts firing in one direction are unchanged.
- The `direction` of such an alert is `"both"`, where it was `"dry"`. Its `rp` is the average return period of the rarer of the two signals and the new alert column `rp_direction` its direction, which equals `direction` for the other alerts. The global map of the campaign and the map of the web page colour the country by them, so by its rarer signal: Guyana is blue for a 1-in-24-year wet signal and was light orange for the 1-in-5-year dry one.
- The country map shows both on one image: each unit is coloured in the direction of its larger return period (`palette_seas5_anomaly$unit_fill()`), the legend has the dry and the wet scale and the title reads "unusually dry or wet". Before, the wet units were grey.
- The alert title gives the share of each direction, the plot title reads "Unusually dry and wet" and its subtitle gives both counts.
- On the trimester plot, a trimester firing in both directions is one bar split in a dry and a wet half, each with its average return period. It was drawn as two full bars on two rows.
- The headline starts with "Drier and wetter" and names the strongest admin units of either direction. The summariser input has one signal line per direction and the direction of each admin unit, and `prompts/long.txt` asks for the share, rarity and admin units of each direction.
## 0.7.0.5 (9 December 2026)
- The `monitor_seas5_anomaly` workflow gives the monitoring script 60 minutes instead of 20. The run of 8 December needed about 18 minutes, and the manual run of 9 December was cut off by the 20 minute timeout.
## 0.7.0.4 (9 December 2026)
- On the `seas5_anomaly` country map, every in-season admin unit with hindcast skill below 0.3 is hatched as low skill, whatever its return period (`palette_seas5_anomaly$unit_class()`). Before, a low-skill unit was only hatched when its return period reached the signal threshold and was otherwise grey, so grey mixed assessed and unassessed units and the dry and wet maps of a trimester hatched different units. Grey and the return period colours now only show the units the signal counts.
## 0.7.0.3 (8 December 2026)
- The `acled_conflict` long prompt asks for one paragraph without formatting, as the `jrc_agricultural_hotspots` and `seas5_anomaly` prompts do. The model had returned the summary as a bullet list, which the email shows on one line with the dashes in the text.
## 0.7.0.2 (8 December 2026)
- For indicators whose email only covers locations with a Humanitarian Response Plan (`seas5_anomaly`), the Slack alert of `check_signals_updates.R` also links the draft email campaign, next to the archive campaign with all locations, so the version subscribers receive can be checked before triage. The link is left out when no email campaign was created.
## 0.7.0.1 (7 December 2026)
- `seas5_anomaly` only alerts on issuances from November 2026 (`alert_seas5_anomaly$seas5_first_issuance`, was January 2026), and a first run only creates the signals of that issuance: later issuances in the forecast history are left to the monthly run, which sends them out.
- `seas5_anomaly` summaries take minutes instead of hours and half the AI calls. The headline is no longer written by the model but built from the direction, the season and the two admin units with the largest return period, in the same form as before; `prompts/short.txt` is removed. The long summaries of all alerts are requested at the same time, at low reasoning effort and with a 90 second timeout per request.
- `get_summary()` in `azure_script.py` takes an optional `reasoning_effort` and `timeout`, and the new `get_summaries()` (`python_setup$get_summaries_r()`) sends the requests of several inputs from parallel threads. Other indicators are unchanged.
## 0.7.0.0 (5 December 2026)
- Added the `seas5_anomaly` indicator, which signals unusually dry or wet seasonal rainfall forecasts from ECMWF SEAS5. It reads the processed signal inputs written by `ds-seas5-skill` from the projects blob container and fires per country when at least 50% of in-season admin 1 areas have a return period of 5 years or more with moderate forecast skill. Signals resting on fewer than 3 in-season areas are flagged in the title and summary.
- Added a rainfall bar chart, a redesigned return-period map and a palette for the indicator, plus AI-generated long and short summaries built from the structured signal data (`src/indicators/seas5_anomaly/prompts`). The prompts describe rarity as "about once every X years" and do not use the word "event", compass directions or "nationwide".
- Added a `monitor_seas5_anomaly` workflow (Python and Azure OpenAI setup for the summaries, run on days 6-10 of each month after the monthly SEAS5 issuance, already-issued signals are skipped) and a `cloud_storage` container helper for the SEAS5 inputs. Added `seas5_anomaly` to the triage workflow indicator options. Added the `seas5_anomaly` row to `src-static/update_indicator_mapping.R`, with its Mailchimp interest, folder, static segment and banner.
- When `HS_FIRST_RUN` is `TRUE`, `seas5_anomaly` reads the full history file `signal_inputs_adm1.parquet` from the `projects` container instead of `signal_inputs_adm1_latest.parquet`.
- `seas5_anomaly` is a single indicator covering dry and wet forecasts, with one module, Mailchimp mapping row, triage option, monitoring workflow and set of files in storage (`output/seas5_anomaly/`). A country alerts at most once per issuance month, keeping the first signal by shortest lead, then largest qualifying share, then dry before wet. Admin 1 areas with low forecast skill are left out of the share instead of counting as not qualifying. When several trimesters of an issuance meet the threshold, the country map and the global map show only the first, the one of the alert. Added tests in `src/indicators/seas5_anomaly/__tests__`.
- `seas5_anomaly` skips the 180-day filter: `filter_alerts()` keeps its alerts of the past 90 days unless the same location and issuance was already sent. Other indicators are unchanged. Added tests in `src/signals/__tests__/test-filter_alerts.R`.
- Campaigns can show one image for the whole campaign under the list of locations, when the indicator module exports `campaign_image()`. `seas5_anomaly` uses it for a world map in the Equal Earth projection colouring the alerting countries by direction. `fit_canvas()` now also fits projected maps.
- When the indicator module exports `campaign_page_url()`, the email only covers locations with a Humanitarian Response Plan and links to that page, while the archive campaign still covers all locations. No email is created when none of the alerting locations has a plan. `seas5_anomaly` uses it.
- Added `src/pages/build_pages.R` and the `publish_pages` workflow, which build and deploy a GitHub Pages site with the `seas5_anomaly` signals of all locations after each triage run. The front page has a menu of the forecast issuances, a world map of the locations with a signal in the chosen issuance (same colours as the campaign map) and a menu of those locations; picking a location in the menu, on the map or in the list opens a page with the signal of that location only (`seas5_anomaly/YYYY-MM/ISO3.html`). The email links to the front page opened on its issuance (`?issuance=YYYY-MM`). The map colours need the direction and return period of each signal, which are recomputed from the SEAS5 forecast history (`raw(full_history = TRUE)`). Requires GitHub Pages to be enabled on the repository with GitHub Actions as the source.
- `seas5_anomaly` headlines all follow one structure and name the season of the signal with full month names ("Unusually wet November to January rains forecast, strongest in ..."): the season is passed to the short prompt explicitly, and other trimesters are no longer mentioned in the headline. Long summaries name every trimester by its abbreviated months as in the plot titles, with both years when the season crosses a year ("Nov 2026–Jan 2027" or "Mar–May 2027" instead of "NDJ 2026"), and always write "areas in their rainy season" in full, and return periods above 30 years are given as "less often than once every 30 years" rather than their value, which the record caps at 46 years.
- `download_shapefile()` allows 15 minutes per download instead of R's default of 60 seconds, which large boundary files such as the Indonesia admin 1 file on fieldmaps.io exceeded, leaving the campaign without a map.
- `seas5_anomaly` images share four return period classes (under 5, 5–10, 10–30, 30+ years, `palette_seas5_anomaly$rp_fill()`), each with one colour from the HDX design system: the warning ramp for dry, the primary ramp for wet and the neutral grey below 5 years in either direction. The class comes from the rounded value shown on the image. All three images use the same legend above the image, "Return period (years)", drawn as a row of joined chips (`style_seas5_anomaly$legend_guide()`).
- `seas5_anomaly` world map: drawn above the list of locations, cropped to the land without Antarctica. Monitored countries without a signal take the neutral grey, labelled "Under 5 or no signal", and countries that are not monitored are white with their own "Not monitored" chip; `campaign_image()` now also receives the wrangled data.
- `seas5_anomaly` country chart: bars are coloured by the class of the average return period instead of percent of normal, without percentages. The trimester of the signal has a dark ring and a note pointing to the map; the red outline is gone. Trimesters that are not assessed are dashed boxes labelled "off season" or "no skilful admin unit in season". Month boundaries have light gridlines.
- `seas5_anomaly` country map: off-season admin units are white and low-skill ones white with light hatching, both with a chip in the legend, which also names the direction of the signal ("Dry" or "Wet") after the rarest class.
- All indicator images are drawn for the 612 px they are shown at in the email and saved at twice that width, with sizes given in display pixels (`src/images/pixels.R`); `mc_upload_plot()` sets the resolution from the width of the image. The email image block has 24 px side padding so images line up with the text, and table images are shown at the same width as the others.
- `theme_signals()` and `map_theme()` follow the HDX dataviz guidelines: 23 px Merriweather title, 14 px subtitle, 12 px for all other text, the neutral text colours instead of the light grey, 1 px gridlines, no tick marks, map legends above the map and the UN disclaimer in italic. Titles and caption notes longer than the image are wrapped.
- Line charts (`plot_ts()`) use a 3 px line without the gradient fill, halo and axis line. The INFORM severity chart uses the primary blue and now draws its source line, which was computed but never shown. The market monitor chart has a zero baseline, the IPC chart 3 px lines and 12 px phase labels, and the agricultural hotspots grid has its legend on top, a dark ring on the declared month and fills the width of the image.
- `seas5_anomaly` only alerts on issuances from January 2026 (`alert_seas5_anomaly$seas5_first_issuance`), so a first run over the full forecast history does not create signals for earlier years.
- The Slack update (`check_signals_updates.R`) says for `seas5_anomaly` how many of the locations are in the email, which only covers those with a Humanitarian Response Plan, and links to the page with all locations, live once the signals are approved. A failed request for the status of a workflow now names its indicator through the function argument instead of a global variable.
- The `seas5_anomaly` email banner uses a smaller, fully white ECMWF logo, in line with the banners of the other indicators.
- `seas5_anomaly` text refers to admin units everywhere (prompts, alert title, images, documentation). Headlines read "Drier/Wetter <first month> to <last month> forecast, strongest in ..." so the list of locations does not repeat "unusually dry/wet", and the long summary says it once.
- `seas5_anomaly` signals when at least 50% of in-season admin 1 areas qualify (was 60%), the bar chart labels show the average rather than the median return period of the in-season areas, and the map legend wraps into two rows for wide countries with a bottom legend so it no longer runs off the canvas.
## 0.6.3.3 (1 December 2026)
- Fixed plot and map text rendering on Ubuntu 26.04, the cause of the missing signals between 19 October and 30 November. `showtext` 0.9-7 cannot render glyph bitmaps with FreeType 2.14.2, which ships with Ubuntu 26.04: every text label raised `freetype: error code 98` and R then segfaulted. `showtext` is now pinned at 0.9-8 in `renv.lock`, which includes the upstream fix. Checked on both `ubuntu-24.04` and `ubuntu-26.04` runners with `theme_signals()`.
- The `monitor_*.yaml` workflows run on `ubuntu-latest` again; the `ubuntu-24.04` pin from 0.6.3.1 is no longer needed.
## 0.6.3.2 (30 November 2026)
- Fixed workflows reporting success when R crashes. The `nick-fields/retry` action only treats a positive exit code as a failure; when R segfaults it is killed by a signal, which Node reports as a `null` exit code, so the step passed without a retry. This hid the font rendering crash fixed in 0.6.3.1 for six weeks. The `Rscript` command in all `monitor_*.yaml` workflows and in `triage_signals.yaml` now ends with `|| exit 1`, so bash turns a signal death into exit code 1 and the step retries, then fails.
## 0.6.3.1 (30 November 2026)
- Fixed no signals being generated since 19 October. `ubuntu-latest` moved to Ubuntu 26.04, where R segfaults while drawing plot and map text (`freetype: error code 98`, then `caught segfault` in `grid.Call.graphics(C_text, ...)`) inside `generate_images()`. Every monitor that found a new alert crashed before saving it, while the job still reported success. All `monitor_*.yaml` workflows now run on `ubuntu-24.04` until font rendering works on 26.04.
## 0.6.3.0 (22 October 2026)
- Removed the `Publish PROMPTS.md` workflow (`.github/workflows/publish_prompts.yml`) and its `src/repo/publish_prompts.R` script. The `docs/` folder was removed from the repo in July, but the script still wrote to `docs/PROMPTS.md`, so the workflow failed with `cannot open file 'docs/PROMPTS.md': No such file or directory` on any pull request that added or changed an indicator prompt file (first hit by #362).
## 0.6.2.9 (20 October 2026)
- Fixed all scheduled workflows failing at the `Set up environment` step with `Error installing package 'later'`. `ubuntu-latest` moved to Ubuntu 26.04 (glibc 2.43, GCC 15), where `later` 1.4.4 no longer compiles because its bundled tinycthread clashes with the C23 `once_flag` type. `later` is now pinned at 1.4.8 in `renv.lock`, which includes the upstream fix (1.4.7).
## 0.6.2.8 (19 October 2026)
- Map legend text now uses Roboto instead of Roboto Mono, so labels such as "Rural" match the rest of the map text.
- Fixed bullet points ("-") in IPC/CH food insecurity recommendation summaries running together as one paragraph in the email. A new `format_bullets()` (`src/utils/format_bullets.R`) puts a `<br>` before each bullet so every bullet starts on a new line.
## 0.6.2.7 (19 October 2026)
- Fixed the title, legends and caption of narrow maps (e.g. Afghanistan IPC) starting well inside the image and running off its right edge. `save_map()` now calls the new `fit_canvas()` (`src/images/maps/fit_canvas.R`), which widens the map limits so the panel fills the room left after the title, legends and caption. The map stays centered and larger, and the annotations line up with the left edge of the canvas.
- Map legends are no longer forced to stack vertically; the smaller legends from 0.6.2.6 fit side by side.
## 0.6.2.6 (19 October 2026)
- Fixed map legends being oversized in campaigns. Legend headings (16pt) were larger than the map title (14pt) and legend values (13pt) were large for the 6 inch canvas, which shrank the map, left excess white space on the left, pushed the caption off the canvas and spaced legend rows far apart. Map legends now use 11pt headings, 9pt values, smaller keys and tighter row spacing.
## 0.6.2.5 (19 October 2026)
- Fixed the IPC/CH food insecurity map legends running outside the map canvas in campaigns. Maps with both an area phase and a settlement legend placed them side by side, which overflowed wide bottom legends. Map legends are now stacked vertically and left-aligned.
- Fixed `save_map()` ignoring its per-country size overrides: it computed them but saved with the `iso3_map_settings.json` dimensions, so the Chile (CHL) 6x6 override never applied. Chile maps now render at 6x6.
## 0.6.2.4 (2 October 2026)
- Fixed point map titles (e.g. IDMC displacement for Cameroon) running outside the map canvas and truncating the year on narrow maps (#359). The title is now aligned to the left edge of the canvas and its font size scales with the canvas width, so it stays on one line.
## 0.6.2.3 (17 September 2026)
- Fixed the JRC agricultural hotspots pipeline failing with `Missing location information`. JRC renumbered their ASAP0 country ids, so the `input/asap_iso3.parquet` mapping matched every country to the wrong ISO3 code and six to none. ISO3 codes are now derived from the `asap0_name` column of the JRC file via `names_to_iso3()`, and the stale ASAP id mapping (`asap_to_iso3()`, `src-static/update_asap_codes.R` and its workflow) has been removed.
## 0.6.2.2 (15 September 2026)
- Removed the `push` trigger from the Triage Signals workflow, so it only runs on `workflow_dispatch` like every other run workflow. The trigger dated from the workflow's initial setup and fired on every push to every branch, where the required `INDICATOR_ID` input is unset, so the job failed with `Environment variable 'INDICATOR_ID' is empty or not set.` on each push to `main` and to every pull request branch.

## 0.6.2.1 (15 September 2026)
- Fixed the HDX dataset link in IDMC displacement campaigns. `info()` built `hdx_url` from the retired `idmc-event-data-for-{iso3}` slug, which now 404s on HDX; it uses the current `{iso3}-idmc-idu-events` slug instead. This affected both the `hdx_url` column and the "Access the data directly on HDX" link in the email body.

## 0.6.2.0 (11 September 2026)
- Fixed the IDMC disaster/conflict map generation erroring out and deleting all campaign content whenever a real displacement point fell inside a location's remote territory that's deliberately trimmed from its display basemap (e.g. Hawaii and Guam for the USA, Easter Island for Chile). The boundary check now falls back to the location's full, untrimmed boundary before treating a point as bad data, instead of the previous one-off per-country hotfix approach.
- Added test coverage and a CI test entry for `src/images/maps`, which previously had none.
## 0.6.1.1 (11 September 2026)
- Added `src/signals/__init__.R` to the `test_signals.yml` CI matrix, so the `src/signals` tests added alongside `update_homepage_signals()` actually run on pull requests.

## 0.6.1.0 (10 September 2026)
- Added `update_homepage_signals()`, which maintains `output/hdx_signals_latest3.csv`, the rolling window of the latest three signals displayed on the HDX homepage. On each approved triage one signal is added below the header and the oldest is dropped. Where a campaign covers several locations, the signal is chosen by preferring HRP locations, then `High concern` alerts, and picking at random among whatever remains.
- Moved the renaming of signals columns for HDX outputs into `format_signals_hdx()`, shared by the HDX dataset and the homepage file.
- Added a step to the triage workflow that opens a pull request with the updated homepage file, since it is a repository file rather than an Azure output and `main` requires a pull request that the Actions token cannot bypass. It only runs on manual triage runs.

## 0.6.0.0 (24 July 2026)
- Restyled Signals line/fatalities charts, the JRC hotspot matrix, point maps, the market monitor bar chart, and the Mailchimp email template to match the HDX website 2025 redesign (Merriweather/Roboto typography, new primary blue and neutral tokens).
- Fixed a heatmap bug where a stray grid line could show through months with no data, and where the declared-month focus ring matched every tile instead of just one.
- Fixed the heatmap dropping missing months entirely instead of rendering them as empty "No hotspot" cells.
- Pinned the lint workflow's `lintr`/`box.linters` versions to match `renv.lock`, instead of always installing the latest CRAN release.

## 0.5.0.0 (3 March 2026)
- Switch to Azure for the summarization module
- Switched to gpt-5
- Modified prompt for IDMC
- Adjusted tests

## 0.4.0.0 (6 February 2026)

### Improved Map plotting, updated requirements, improved track summary input

- Improved map plotting functions for better aesthetics (no box).
- Updated requirements for the IDMC package
- Improved tracking of manual summary to run locally on Windows machines.

## 0.3.0.0 (9 January 2026)

### Modified IPC Column names

- Modified IPC data column name to refelct API changes

## 0.2.21.0 (22 December 2025)

### Ensure UTF 8 encoding for summary (displacement)

- Ensure UTF 8 encoding when processing info in summary_displacement.

## 0.2.20.0 (24 November 2025)

### Track AI summary inputs

- Track AI summarizer inputs, manual info, and outputs for debugging and checks.

## 0.2.19.0 (12 November 2025)

### Add extreme_case column in alert dataframes for all indicators.

- Bypass 180-day filter if `extreme_case` flag is `TRUE` in alert dataframes for all indicators.

## 0.2.18.0 (6 November 2025)

### Add extreme_case flag for Phase 5 alert exceptions in IPC Food Insecurity

- Bypass 180-day filter for IPC Food Insecurity Phase 5 increases using `extreme_case` flag.

## 0.2.17.0 (5 November 2025)

### Add manual context update script

- Added script to incrementally update manual context information by appending new rows to `input/manual_context_info.csv`.

## 0.2.16.0 (3 November 2025)

### Fix upload blob on Azure container for PDF reports in run_overview_analysis

- The container parameter now correctly uses a container object instead of a string in upload_blob.

## 0.2.15.0 (30 October 2025)

### Bug Fix

- Ensure manual_info is preserved in summary for multiple indicators.

## 0.2.14.0 (30 October 2025)

### Improve get manual contextual information

- Improve get manual information.

## 0.2.13.0 (30 October 2025)

### Fix import error 

- Add module import in summary_displacement.

## 0.2.12.0 (16 October 2025)

### Add manual contextual information 

- Add manual contextual information injection system 

## 0.2.11.0 (19 September 2025)

### Signals overview analysis

- Generate reports on generated signals in general and by country in the last X years. 

## 0.2.10.0 (5 September 2025)

### Fix IPC scraping

- Add user agent to scrape IPC information

## 0.2.9.0 (1 September 2025)

### Modify campaign template

- Modify campaign template adding additional disclaimer

## 0.2.8.0 (31 August 2025)

### Modify ACAPS data update frequency

- Modify ACAPS data update frequency to weekly from monthly

## 0.2.7.0 (31 July 2025)

### Add Run folder

- Create Run folder for facilitating the running of the Signals code in GitHub Actions

## 0.2.6.0 (30 July 2025)

### ACLED API update

- Update ACLED data fetching using OAuth

## 0.2.5.0 (25 July 2025)

### Added workflow

- Add workflow to triage Signals


## 0.2.4.0 (18 June 2025)

### Template modification

- remove Centre address from campaign template

## 0.2.3.0 (22 May 2025)

### Map improvement

- Add XAP to IND in `update_adm0_sf`

## 0.2.2.0 (24 April 2025)

### Bug fix

- Add missing library to be imported in `update_adm0_sf`

## 0.2.1.0 (19 March 2025)

### Dataset

- Add INFORM Severity Index among the monitored datasets.

## 0.2.0.4 (03 December 2024)

### Logging

- fix logging bug in `monitoring_log_setup()` so that `log_levels` are appropriately registered from default or selected inputs.

## 0.2.0.3 (03 December 2024)

### Visualization

- improve `food_insecurity_ts()`. Adding space between x axis ticks and
increasing the length of the x axis ticks.

## 0.2.0.2 (03 December 2024)

### Runs

- add `nick-fields/retry@v3` action for all `monitor_*` GHA yaml files so that
the scripts will run 1 extra time in case of failure.

## 0.2.0.1 (25 November 2024)

- bugfix to on `generate_signals()`. Attached `ind_module` module name space to 
all instance where  `indicator_id` was used.

## 0.2.0.0 (22 November 2024)

### System

- Setup testing for `email` and `utils` folders, as well as documentation on how
to setup testing for other modules
- Implemented new module structure for indicators that streamlines the process of
passing indicators to `generate_signals()`, to mirror OOP class/method approaches

## 0.1.14.6 (20 November 2024)

### Runs

- Add `Run user analytics` GitHub Action (run every Monday) to store and compile data for user research/analytics initiative

## 0.1.14.5 (13 November 2024)

### System

- Add numerical iso codes to be ignored in `location_codes$ison_to_iso3()`

## 0.1.14.4 (30 October 2024)

### System

- Small fix to `triage_signals()` to check for environment variable presence prior
to sending emails

## 0.1.14.3 (29 October 2024)

### System

- Add DO_NOTHING command and a double confirmation for critical actions when
triaging a signal.


## 0.1.14.2 (2 October 2024)

### Runs

- Move `acled_conflict` and `idmc_displacement_...` runs to be daily rather than
only on Tuesdays

## 0.1.14.1 (1 October 2024)

### System

- Properly imported `template_data` in `triage_signals.R`
- Fix the admin-0 loading

## 0.1.14.0 (26 September 2024)

### Mapping

- Maps for `acled_conflict` changed to filter out points lying outside the base
administrative boundaries

### idmc_displacement_conflict

- Created custom filtering for IDMC data to ensure time series for countries
are only analyzed after consistent coverage begins, contained in
`input/idmc_dates.parquet`

## 0.1.13.3 (23 September 2024)

### System

- Ensured env variables were properly imported across modules
- Upgraded R version to 4.4.1, upgrading packages to use new `{Matrix}` package
with breaking changes
- Updated all packages in `{renv}` lock file

## 0.1.13.2 (17 September 2024)

### System

- Moved to `{box.linters}` package to allow comprehensive linting of a project
using `{box}` for module management

## 0.1.13.1 (19 August 2024)

### System

- Members call to retrieve the HDX Signals Mailchimp audience fixed to iterate
if the audience is more than 1,000 subscribers, as the API limits returns to
1,000 entries total

- Triage setup fixed so that user input message is not cut off by the character
limit in `readline()`

## 0.1.13.0 (14 August 2024)

### Signals

- Changed the signals detection logic to only look for new signals in the past 60
days. Previously, looked at the past 90 days, but when reviewing a signal from
around 80 days in the past, the team decided this was too old

### System

- Extended buffer for checking if admin boundaries covered geometries to account
for naval encounters when an issue was detected for ACLED in Cameroon

## 0.1.12.0 (6 August 2024)

### System

- Added buffering to administrative boundaries when checking if it covers other
geometries, and simplified the geometries to check for speed

## 0.1.11.1 (2 August 2024)

### System

- Clean up `logger` config by consolidating all setup to `.Rprofile`

## 0.1.11.0 (1 August 2024)

### acled_conflict

- ACLED conflict monitoring scope has expanded to monitor fatalities from all
events, including protests and riots, rather than simply specifically violent
events
- Changed plot and map titles to reflect expanded coverage of all event types,
referring now to `X fatalities` and `Reported events` respectively

### Maps

- Added functionality to reduce the basemap for countries like the USA where certain
geographies (e.g. Alaska) should be dropped if no data is falling within them
- Reduced the cities plotted on the USA basemap as these cluttered the visualizations

### Time series plots

- For `idmc_displacement_{driver}` and `acled_conflict`, time series plots are now
filtered to only show data up until the date that a signal was generated
- Plot data filtering for the same indicators is now done numerically to filter data
every 30 days from the date of the signal, rather than based on day of the month,
to ensure no overlap in rolling sums

## 0.1.10.1 (30 July 2024)

### System

- Turned click tracking back on for new campaigns now that Mailchimp quarantine
issue is likely resolved
- Suppressed geometry warnings in `map_food_insecurity.R` when the data is
for LAC

## 0.1.10.0 (22 July 2024)

### idmc_displacement

- Implemented new method to monitor with the update to `{idmc}` and adjusted signals
thresholds for displacement
- All signals re-generated with the new methods

### System

- Setup `HS_FIRST_RUN` and `HS_LOCAL` to be passed to `generate_signals()` as
environment variables

## 0.1.9.0 (17 July 2024)

### Documentation

- Published the AI summarization prompts in the GitBook, and automated publishing
whenever prompts are edited or added in `src/indicators`
- Small documentation fix in `cloud_storage.R`

### System

- Add functionality to automatically read Excel files from cloud storage in `read_az_file()`
- Added custom location name handling for `C. African Rep.`
- Implemented `input/asap_iso3.parquet` mapping of ASAP codes to ISO3 codes
- Added `asap_to_iso3()` function `location_codes.R`

### jrc_agricultural_hotspots

- Use `asap_to_iso3()` mapping instead of name mapping in `raw_agricultural_hotspots.R`

### System

- Implement `HS_DRY_RUN` and `HS_FIRST_RUN` environment variables to determine
how `generate_signals()` and its helpers create signals
- Use `HS_FIRST_RUN` to ensure that all plots in the first run are filtered to
the date of the alert
- Change `triage_signals()` to accept the `test` argument rather than `dry_run`
to avoid confusion with the env variable

## 0.1.8.0 (16 July 2024)

### jrc_agricultural_hotspots

- Changed AI summarization prompt to ensure no formatting included in output

### wfp_market_monitor

- Changed caption to plot slightly to use the wording "food baskets"

## 0.1.7.0 (11 July 2024)

### idmc_displacement

- Moved to new version of [idmc](https://github.com/OCHA-DAP/idmc) that filters
out potentially duplicated entries in the IDU

### System

- Added automatic checks to ensure the Signals version is incremented and recorded
in this file

## 0.1.6.1 (10 July 2024)

### System

- Added ability to archive signals without sending them in the rare case there is
a decision not to send out a signal

## 0.1.6.0 (9 July 2024)

### System

- Added single quotes ' to trimming rules from AI summary outputs

### Visuals

- Ensured that city labels on maps is less likely to overlap with city points
- Added yearly breaks to time series plots if visual spans 3 or more years

### wfp_market_monitor

- Changed the email text based on comments from WFP

### ipc_food_insecurity

- Fixed links in the 'Further information' section

## 0.1.5.0 (4 July 2024)

### who_cholera
- Cholera monitoring script updated to run on the Mailchimp system, with a new
automatic monitoring worfklow to match that for the other, subscribable datasets

## 0.1.4.1 (3 July 2024)

### System

- Setup weekly backup of Mailchimp audience

## 0.1.4.0 (2 July 2024)

### Data
- Data dictionary for Signals CSV created and added to HDX

### System

- Turned off link tracking for new campaigns to prevent email quarantining

## 0.1.3.1 (1 July 2024)

### System

- Slack alerts for new signals now contain # of recipients for the signal

## 0.1.3.0 (27 June 2024)

### ipc_food_insecurity

- Removed points from map legend for phases to avoid confusion
- Improved `ch_sit_rep.txt` and `ipc_sit_rep.txt` summarization prompts

## 0.1.2.1 (24 June 2024)

### Documentation
- Added documentation on static assets in Azure and new approach to versioning

## 0.1.2.0 (20 June 2024)

### Maps
- New country boundaries spatial data used for locations that do not
have COD boundaries, replacing the simplified boundaries used previously
- Added country labels for single multilocation IPC map (Nicaragua, El Salvador,and Honduras)

### System
- ISO3 codes added to the location boundary GeoJSON files
- Added additional level to semantic versioning, `0.0.0.X`, to be used
for patch changes that do not impact the signals, such as changes to documentation
or changes like the above (adding ISO3 codes to internal files for our convenience)
- Pass `HS_HDX_BEARER` env var to `update_assets.yaml` action

## 0.1.1 (11 June 2024)

### Email
- Fix grammatical error in the footer text linking to the HDX website

## 0.1.0 (10 June 2024)

- Initial release of HDX Signals.
