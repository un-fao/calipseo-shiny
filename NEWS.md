# **calipseo-shiny - [v3.2.1](https://github.com/un-fao/calipseo-shiny/releases/tag/v3.2.1) - 2026-12-16**

## Bug fixes

* [#441](https://github.com/un-fao/calipseo-shiny/issues/441) Artfish excel report generation fails

## Enhancements

* [#439](ttps://github.com/un-fao/calipseo-shiny/issues/439) Artfish - Overview UI - Refactor filters UI to improve user experience

## New requirements

- [artfishr](https://github.com/fdiwg/artfishr/releases/tag/0.1.20261216) R package (0.1.20261216 pre-release)

# **calipseo-shiny - [v3.2.0](https://github.com/un-fao/calipseo-shiny/releases/tag/v3.2.0) - 2026-12-07**

## Bug fixes

* [#424](https://github.com/un-fao/calipseo-shiny/issues/424) Computation - release of dependent indicators is broken
* [#428](https://github.com/un-fao/calipseo-shiny/issues/428) Artfish draft report - Reference data queries - joining fails with MySQL 8.4 due data type mismatch
* [#432](https://github.com/un-fao/calipseo-shiny/issues/432) Artfish draft report - Reference data queries - Reference codelist IDs need to be coerced to character

## New features

* [#421](https://github.com/un-fao/calipseo-shiny/issues/421) API - User profile & mechanism to load modules based on user role restrictions
* [#411](https://github.com/un-fao/calipseo-shiny/issues/411) API - Country profile & params
* [#435](https://github.com/un-fao/calipseo-shiny/issues/435) API - Codelists 
* [#410](https://github.com/un-fao/calipseo-shiny/issues/410) API - Artfish data queries – Tier 1 (`A1/A2`,`B1/B2`,`C`,`D` + effort survey periods)

## Enhancements

* [#427](https://github.com/un-fao/calipseo-shiny/issues/427) Create specific accessor for Bahrain effort data
* [#429](https://github.com/un-fao/calipseo-shiny/issues/429) Support custom shift in active days data query for BHR / 2026

## New requirements

- [fdishinyr](https://github.com/fdiwg/fdishinyr/releases/tag/0.1.20261123) R package (0.1.20261204 pre-release)
- [artfishr](https://github.com/fdiwg/artfishr/releases/tag/0.1.20261123) R package (0.1.20261207 pre-release)


# **calipseo-shiny -[v3.1.1](https://github.com/un-fao/calipseo-shiny/releases/tag/v3.1.1) - 2026-11-22**

## Bug fixes

* [#424](https://github.com/un-fao/calipseo-shiny/issues/424) Computation - Release of dependent indicators is broken


# **calipseo-shiny -[v3.1.0](https://github.com/un-fao/calipseo-shiny/releases/tag/v3.1.0) - 2026-11-17**

## Bug fixes

* [#404](https://github.com/un-fao/calipseo-shiny/issues/404) Fix table names in Artfishr SQL queries (from effort surveys)
* [#414](https://github.com/un-fao/calipseo-shiny/issues/414) Home counters - Fix wrong reference SQL queries for captains / owners
* [#416](https://github.com/un-fao/calipseo-shiny/issues/416) Artfish B2 Effort query - wrong join landing sites / frame survey
* [#417](https://github.com/un-fao/calipseo-shiny/issues/417) artfishr - Activity coefficient - Control in case missing values for fleet_engagement_number

## Enhancements

* [415](https://github.com/un-fao/calipseo-shiny/pull/415) Remove 'fishing_unit' filter in Artfish data queries

## CI/CD

* [#406](https://github.com/un-fao/calipseo-shiny/issues/406) Set-up CI/CD for review branch
* [413](https://github.com/un-fao/calipseo-shiny/pull/413) CI: accept the OpenID Connect redirect when waiting for the load balancer

# **calipseo-shiny -[v3.0.2](https://github.com/un-fao/calipseo-shiny/releases/tag/v3.0.2) - 2026-10-29**

## Enhancements

* [#402](https://github.com/un-fao/calipseo-shiny/issues/402) Artfish D Landings query filter on fishing trip type

# **calipseo-shiny -[v3.0.1](https://github.com/un-fao/calipseo-shiny/releases/tag/v3.0.1) - 2026-10-28**

## Enhancements

* [#399](https://github.com/un-fao/calipseo-shiny/issues/399) Reporting - Nominal catches - propagate species group conversion factors

# **calipseo-shiny -[v3.0.0](https://github.com/un-fao/calipseo-shiny/releases/tag/v3.0.0) - 2026-10-19**

## New requirements

- [artfishr](https://github.com/fdiwg/artfishr/releases/tag/0.1.20261019) R package (0.1.20261019 pre-release)

## Enhancements

* [#378](https://github.com/un-fao/calipseo-shiny/issues/378) Renaming tables to align on calipseo-model 2.0.0-RC1
* [#382](https://github.com/un-fao/calipseo-shiny/issues/382) Create specific accessor for Bahrain active vessels
* [#383](https://github.com/un-fao/calipseo-shiny/issues/383) Create specific accessor for Bahrain active days
* [#384](https://github.com/un-fao/calipseo-shiny/issues/384) Add minor_strata to all Artfishr SQL queries
* [#336](https://github.com/un-fao/calipseo-shiny/issues/336) Computation module scalability and user-friendliness enhancements
* [#393](https://github.com/un-fao/calipseo-shiny/issues/393) Add missing logos for VUT / SOM
* [#394](https://github.com/un-fao/calipseo-shiny/issues/394) Move Artfish modules to Statistics (computation) menu
* [#395](https://github.com/un-fao/calipseo-shiny/issues/395) Display 'No results' UI on Artfish UI when no results

## New features

* [#387](https://github.com/un-fao/calipseo-shiny/issues/387) Support Household type Artfishr queries

## Bug fixes

* [#396](https://github.com/un-fao/calipseo-shiny/issues/396) Computation module triggers reload of Artfish explorer modules

# **calipseo-shiny [v2.3.2](https://github.com/un-fao/calipseo-shiny/releases/tag/v2.3.2) - 2026-11-16 (Patch revision)** 

## Bug fixes

* [#417](https://github.com/un-fao/calipseo-shiny/issues/417) artfishr - Activity coefficient - Control in case missing values for fleet_engagement_number

# **calipseo-shiny [v2.3.1](https://github.com/un-fao/calipseo-shiny/releases/tag/v2.3.1) - 2026-06-21** 

## Bug fixes

* [#377](https://github.com/un-fao/calipseo-shiny/issues/377) Align getLocalCountryDataset on calipseo-data dir

# **calipseo-shiny [v2.3.0](https://github.com/un-fao/calipseo-shiny/releases/tag/v2.3.0) - 2026-06-19**

## Bug fixes

* [#368](https://github.com/un-fao/calipseo-shiny/issues/368) `dplyr::mutate` on year column conflicts with `lubridate::year` function
* [#373](https://github.com/un-fao/calipseo-shiny/issues/373) Vessel info - Days at sea computation fails if time difference is 0 (units = secs)
* [#374](https://github.com/un-fao/calipseo-shiny/issues/374) App breaks when no landing site coordinates are available

## Enhancements

* [#367](https://github.com/un-fao/calipseo-shiny/issues/367) Migrate country-specific R scripts to calipseo-data (private) repo
* [#371](https://github.com/un-fao/calipseo-shiny/issues/371) ICCAT T1NC reporting - Addition of conversion factors

## New features

* [#359](https://github.com/un-fao/calipseo-shiny/issues/359) Market Trade data exporter

# **calipseo-shiny [v2.2.2](https://github.com/un-fao/calipseo-shiny/releases/tag/v2.2.2) - 2026-05-01**

## New requirements

- [artfishr](https://github.com/fdiwg/artfishr/releases/tag/0.1.20260501) R package (0.1.20260501 pre-release)

## Bug fixes

- [#366](https://github.com/un-fao/calipseo-shiny/issues/366) Artfish UI - App reload doesn't recompute statistics and blocks refresh button


# **calipseo-shiny [v2.2.1](https://github.com/un-fao/calipseo-shiny/releases/tag/v2.2.1) - 2026-04-30**

## New requirements

- [artfishr](https://github.com/fdiwg/artfishr/releases/tag/0.1.20260430) R package (0.1.20260430 pre-release)

## Enhancements

- [#364](https://github.com/un-fao/calipseo-shiny/issues/364) ArtFish UI modules refresh feature
- [#365](https://github.com/un-fao/calipseo-shiny/issues/365) Support disabling of values UI in Artfish modules

# **calipseo-shiny [v2.2.0](https://github.com/un-fao/calipseo-shiny/releases/tag/v2.2.0) - 2026-04-27**

## New requirements

- [fdishinyr](https://github.com/fdiwg/fdishinyr/releases/tag/0.1.20260415) R package (0.1.20260415 pre-release)
- [artfishr](https://github.com/fdiwg/artfishr/releases/tag/0.1.20260417) R package (0.1.20260417 pre-release)

## Enhancements

- [#338](https://github.com/un-fao/calipseo-shiny/issues/338) i18n management mechanism modernization
- [#339](https://github.com/un-fao/calipseo-shiny/issues/339) Migration of Artfish UI visualization modules to artfishr
- [#363](https://github.com/un-fao/calipseo-shiny/issues/363) Replace magrittr pipe by native pipe

## New features

- [#354](https://github.com/un-fao/calipseo-shiny/issues/354) Artfish UI Explorer modules

## New requirements

- [fdishinyr](https://github.com/fdiwg/fdishinyr/releases/tag/0.1.20260303) R package (0.1.20260303 pre-release)
- [artfishr](https://github.com/fdiwg/artfishr/releases/tag/0.1.20260304) R package (0.1.20260304 pre-release)

# **calipseo-shiny [v2.1.3](https://github.com/un-fao/calipseo-shiny/releases/tag/v2.1.3) - 2026-02-27**

## Corrections

- [#355](https://github.com/un-fao/calipseo-shiny/issues/355) Computation - action buttons don't display anymore on compute

# **calipseo-shiny [v2.1.2](https://github.com/un-fao/calipseo-shiny/releases/tag/v2.1.2) - 2026-02-15**

## Corrections

- [#353](https://github.com/un-fao/calipseo-shiny/issues/353) Nominal catches FDI fishing activities need to include both LANDING and FISHOP activity types


# **calipseo-shiny [v2.1.1](https://github.com/un-fao/calipseo-shiny/releases/tag/v2.1.1) - 2026-02-15**

## Corrections

- [#352](https://github.com/un-fao/calipseo-shiny/issues/352) ICCAT T1NC reporting bugfix (through update of [repfishr](https://github.com/fdiwg/repfishr))

# **calipseo-shiny [v2.1.0](https://github.com/un-fao/calipseo-shiny/releases/tag/v2.1.0) - 2026-02-12**

## Corrections

- [#350](https://github.com/un-fao/calipseo-shiny/issues/350) Computation module - Miss control on available periods in case of no data
- [#351](https://github.com/un-fao/calipseo-shiny/issues/351) Age Pyramid module endless computation in some configs (vessel age based on registration)

## Enhancements

- [#331](https://github.com/un-fao/calipseo-shiny/issues/331) Update Artfish modules linked to the artfish method computation
- [#345](https://github.com/un-fao/calipseo-shiny/issues/345) Migration of Artfish toolbox to artfishr
- [#347](https://github.com/un-fao/calipseo-shiny/issues/347) Computation / Reporting - improve messaging (success, warning, error) to user
- [#349](https://github.com/un-fao/calipseo-shiny/issues/349) Generic chart server - support plot_type argument for default plot type set

## New features

- [#247](https://github.com/un-fao/calipseo-shiny/issues/247) Observer programs shiny modules
- [#330](https://github.com/un-fao/calipseo-shiny/issues/330) Create generic graphical module for multiple type of chart
- [#332](https://github.com/un-fao/calipseo-shiny/issues/332) Enable regional reporting framework with `repfishr`
- [#334](https://github.com/un-fao/calipseo-shiny/issues/334) Multireporting prototype for nominal catches (covering UN-FAO, WECAFC and ICCAT)
- [#337](https://github.com/un-fao/calipseo-shiny/issues/337) Plug FDI shiny utils fdishinyr library

## New requirements

- Use of [calipseo-model](https://github.com/un-fao/calipseo-model) >= [`1.5.0`](https://github.com/un-fao/calipseo-model/releases/tag/v1.5.0) (2026-02-10)
- [fdishinyr](https://github.com/fdiwg/fdishinyr) R package (latest)
- [vrule](https://github.com/fdiwg/vrule) R package (latest)
- [repfishr](https://github.com/fdiwg/repfishr) R package (latest)
- [artfishr](https://github.com/fdiwg/artfishr) R package (latest)
- [shiny.i18n](https://cran.r-project.org/package=shiny.i18n) R package (latest)

# **calipseo-shiny [v2.0.4](https://github.com/un-fao/calipseo-shiny/releases/tag/v2.0.4) - 2025-12-10**

## Corrections

- [#326](https://github.com/un-fao/calipseo-shiny/issues/326) SUR - Review Artisanal validation i18n terms
- [#327](https://github.com/un-fao/calipseo-shiny/issues/327) SUR - Artisanal data validation fails


## Enhancements

- [#324](https://github.com/un-fao/calipseo-shiny/issues/324) Enable RMariaDB timezone_out to ensure country timezone


# **calipseo-shiny [v2.0.3](https://github.com/un-fao/calipseo-shiny/releases/tag/v2.0.3) - 2025-12-01**

## Corrections

- [#303](https://github.com/un-fao/calipseo-shiny/issues/303) Deactivated modules break the sidebar menu UI with `bs4Dash`
- [#316](https://github.com/un-fao/calipseo-shiny/issues/316) Fix getStatPeriods blocking Artfish Montly Reports module
- [#317](https://github.com/un-fao/calipseo-shiny/issues/317) Fix reactivity of plots in Artfish By Species Module
- [#302](https://github.com/un-fao/calipseo-shiny/issues/302) Suriname - Logbook validation file fails

## Enhancements

- [#304](https://github.com/un-fao/calipseo-shiny/issues/304) Add SQL/data accessor for Artfish Effort - boat counting option
- [#311](https://github.com/un-fao/calipseo-shiny/issues/311) Upgrade to latest [artfishr](https://github.com/fdiwg/artfishr) R package

## New features

**Module new features**
- [#243](https://github.com/un-fao/calipseo-shiny/issues/243) Add artisanal data validation module specific to SUR

# **calipseo-shiny [v2.0.2](https://github.com/un-fao/calipseo-shiny/releases/tag/v2.0.2) - 2025-11-13**

## Corrections

- [#297](https://github.com/un-fao/calipseo-shiny/issues/297) Vessel list doesn't show up with data special/latin characters
- [#298](https://github.com/un-fao/calipseo-shiny/issues/298) Vessel profile doesn't show up with data special/latin characters

## Enhancements

- [#300](https://github.com/un-fao/calipseo-shiny/issues/300) Enforce R client UTF-8 character set

# **calipseo-shiny [v2.0.1](https://github.com/un-fao/calipseo-shiny/releases/tag/v2.0.1) - 2025-11-10**

## Corrections

- [#294](https://github.com/un-fao/calipseo-shiny/issues/294) Fix errors for Artfishr - CPUE counting 

# **calipseo-shiny [v2.0.0](https://github.com/un-fao/calipseo-shiny/releases/tag/v2.0.0) - 2025-11-06**


## Corrections

- [#245](https://github.com/un-fao/calipseo-shiny/issues/245) Module Duplication on App Initialization
- [#250](https://github.com/un-fao/calipseo-shiny/issues/250) Incorrect cascading reaction chain for indicator
- [#255](https://github.com/un-fao/calipseo-shiny/issues/255) Computation module UI button events are not destroyed after UI update
- [#284](https://github.com/un-fao/calipseo-shiny/issues/284) Computation module - Selection of an indicator already selected breaks the UI
- [#268](https://github.com/un-fao/calipseo-shiny/issues/268) SQL errors with Artfish active_vessels and landings data acessors
- [#287](https://github.com/un-fao/calipseo-shiny/issues/287) Vessel details - Main indicators (info boxes) are not displayed in some cases

## Enhancements

- [#251](https://github.com/un-fao/calipseo-shiny/issues/251) Cleanout `shinyauthr` related codes (not used anymore in context of ShinyProxy deployments)
- [#257](https://github.com/un-fao/calipseo-shiny/issues/257) Computation module - further code cleaning & improvement of logs
- [#262](https://github.com/un-fao/calipseo-shiny/issues/262) Improve overall application logs and 1st benchmarking iteration
- [#263](https://github.com/un-fao/calipseo-shiny/issues/263) Optimize the module loading strategy
- [#264](https://github.com/un-fao/calipseo-shiny/issues/264) Individual-list - Performance issue with individuals processing for UI
- [#265](https://github.com/un-fao/calipseo-shiny/issues/265) Optimize the URL resolver
- [#221](https://github.com/un-fao/calipseo-shiny/issues/221) Upgrade from `shinydashboard` / `shinydashboardPlus` to `bs4Dash`
- [#276](https://github.com/un-fao/calipseo-shiny/issues/276) Logo handling breaks if logo image is not available
- [#277](https://github.com/un-fao/calipseo-shiny/issues/277) Upgrade from R `4.3.0` to R `4.5.1`
- [#292](https://github.com/un-fao/calipseo-shiny/issues/292) Optimize Docker image size

## New features

- [#244](https://github.com/un-fao/calipseo-shiny/issues/244) Versioning management for computation module and linked modules
- [#246](https://github.com/un-fao/calipseo-shiny/issues/246) Create a new indicator to regionalize artfish result
- [#283](https://github.com/un-fao/calipseo-shiny/issues/283) Computation module - Recover features to generate a report with computation results

# **calipseo-shiny [v1.7.0](https://github.com/un-fao/calipseo-shiny/releases/tag/v1.7.0) - 2025-04-12**

## New features

* [#228](https://github.com/un-fao/calipseo-shiny/issues/228) Support renv and docker caching
* [#236](https://github.com/un-fao/calipseo-shiny/issues/236) Allow text as argument of statistical indicator computation setting
* [#237](https://github.com/un-fao/calipseo-shiny/issues/237) Implement reactivity of modules after tasks are performed in other modules

## Enhancements

* [#235](https://github.com/un-fao/calipseo-shiny/issues/235) Artfish standardization & packaging - refactoring of computation/visualization modules

# **calipseo-shiny [v1.6.0](https://github.com/un-fao/calipseo-shiny/releases/tag/v1.6.0) - 2024-12-13**

## Corrections

* [#222](https://github.com/un-fao/calipseo-shiny/issues/222) i18n call for missing labels fails with sprintf for R >= 4.2
* [#227](https://github.com/un-fao/calipseo-shiny/issues/227) Aberrant values obtained with function 'artfish_year_summary'

_pyramid_chart_server_

* [#226](https://github.com/un-fao/calipseo-shiny/issues/226) Bug in pyramid layout when limited data

## Enhancements

* [#215](https://github.com/un-fao/calipseo-shiny/issues/215) Improve line chart
* [#220](https://github.com/un-fao/calipseo-shiny/issues/220) Artfish standardization & packaging - use for legacy Artfish computation (for now applied to LBN)
* [#223](https://github.com/un-fao/calipseo-shiny/issues/223) Provide translated vocabularies for French

**Computation enhancements**
_computation module_

* [#216](https://github.com/un-fao/calipseo-shiny/issues/216) Add dependancy between indicators
* [#217](https://github.com/un-fao/calipseo-shiny/issues/217) Adjust indicator period coverage
* [#218](https://github.com/un-fao/calipseo-shiny/issues/218) Conditional release behavior of indivators based on dependant indicators
* [#219](https://github.com/un-fao/calipseo-shiny/issues/219) Clean computation module


# **calipseo-shiny [v1.5.4](https://github.com/un-fao/calipseo-shiny/releases/tag/v1.5.4) - 2024-06-11**

## Corrections

**Module corrections**

_artfish_report_

* [#212](https://github.com/un-fao/calipseo-shiny/issues/212) Issue in actualisation of artfish monthly report

_artfish_overview_

* [#214](https://github.com/un-fao/calipseo-shiny/issues/214) Fix counting for artfish overview graphs

## Enhancements

**Computation enhancements**

_Artfish_method_

* [#213](https://github.com/un-fao/calipseo-shiny/issues/213) Add label for main variables of artfish method result


# **calipseo-shiny [v1.5.3](https://github.com/un-fao/calipseo-shiny/releases/tag/v1.5.3) - 2024-04-15**

## Corrections

**Module corrections**

_Pyramid chart_

* [#207](https://github.com/un-fao/calipseo-shiny/issues/207) Pyramid chart - bug with some variable in bar mode

# **calipseo-shiny [v1.5.2](https://github.com/un-fao/calipseo-shiny/releases/tag/v1.5.2) - 2024-03-08**

## Corrections

**Module corrections**

_Logbook details_

* [#204](https://github.com/un-fao/calipseo-shiny/issues/204) Fix logbook details by landing sites

## Enhancements

**Module enhancements**

_computation_

* [#206](https://github.com/un-fao/calipseo-shiny/issues/206) Computation module - rebuild and upgrade

# **calipseo-shiny [v1.5.1](https://github.com/un-fao/calipseo-shiny/releases/tag/v1.5.1) - 2024-03-07**

## Corrections

**Core corrections**

* [#201](https://github.com/un-fao/calipseo-shiny/issues/201) JS select2 provider fails when column handle single values
* [#202](https://github.com/un-fao/calipseo-shiny/issues/202) Sunburst widget fails when single variable is available for breakdown

## Enhancements

**Core enhancements**

* [#203](https://github.com/un-fao/calipseo-shiny/issues/203) Consolidate vessel breakdown maps

# **calipseo-shiny [v1.5.0](https://github.com/un-fao/calipseo-shiny/releases/tag/v1.5.0) - 2024-03-04**

## Corrections

**Core corrections**

* [#166](https://github.com/un-fao/calipseo-shiny/issues/166) Individuals - Add controls for age pyramid on non fishers for no data
* [#188](https://github.com/un-fao/calipseo-shiny/issues/188) Counting of landing sites too restrictive on geographic coordinates availability
* [#189](https://github.com/un-fao/calipseo-shiny/issues/189) Bad filering inside tables of vessel and individual list modules
* [#190](https://github.com/un-fao/calipseo-shiny/issues/190) Select2 js filter not sorting first column
* [#198](https://github.com/un-fao/calipseo-shiny/issues/198) Regression in getStatPeriod argument name
* [#199](https://github.com/un-fao/calipseo-shiny/issues/199) Fix discrepancies in vessels counting
* [#200](https://github.com/un-fao/calipseo-shiny/issues/200) Fix discrepancies in individuals counting

## Enhancements

**Core enhancements**

* [#178](https://github.com/un-fao/calipseo-shiny/issues/178) Make artfish method compatible for multiple sampling strategy
* [#181](https://github.com/un-fao/calipseo-shiny/issues/181) Make computation module more flexible
* [#186](https://github.com/un-fao/calipseo-shiny/issues/186) Make the shiny app rely on external calipseo-data
* [#187](https://github.com/un-fao/calipseo-shiny/issues/187) Move statistical indicators defs to calipseo-data repository
* [#185](https://github.com/un-fao/calipseo-shiny/issues/185) add capability to filter variable categories for table module

**Module enhancements**

_Individuals list_

* [#191](https://github.com/un-fao/calipseo-shiny/issues/191) Full i18n implementation for individuals list
* [#192](https://github.com/un-fao/calipseo-shiny/issues/192) Full i18n implementation for individuals overview

_Vessels list_

* [#194](https://github.com/un-fao/calipseo-shiny/issues/194) Vessel list - Support vessel status (active/inactive)

_Vessels overview_

* [#184](https://github.com/un-fao/calipseo-shiny/issues/184) Vessel overview, update table categories
* [#193](https://github.com/un-fao/calipseo-shiny/issues/193) Full i18n implementation for vessels overview

_pyramid chart_

* [#197](https://github.com/un-fao/calipseo-shiny/issues/197) Manage case when no datafor pyramid chart

## New features

**Core new features**

**Stat new features**

_Saint Lucia (LCA)_

* [#182](https://github.com/un-fao/calipseo-shiny/issues/182) LCA - add statistical indicator for count number of active fisher by category
* [#183](https://github.com/un-fao/calipseo-shiny/issues/183) LCA - add statistical indicator to count active vessel

# **calipseo-shiny [v1.4.0](https://github.com/un-fao/calipseo-shiny/releases/tag/v1.4.0) - 2023-12-05**

## Corrections

**Core corrections**

* [#162](https://github.com/un-fao/calipseo-shiny/issues/162) Computation module - Error with handling local datasets
* [#163](https://github.com/un-fao/calipseo-shiny/issues/163) Computation module - Error with passing temporal args to `computeIndicator`
* [#175](https://github.com/un-fao/calipseo-shiny/issues/175) js_select2_filter_provider.js fails when some item is null

## Enhancements

**Core enhancements**

* [#156](https://github.com/un-fao/calipseo-shiny/issues/156) Computation module - Add support for mode (release/staging) selection for inter-dependent indicators
* [#160](https://github.com/un-fao/calipseo-shiny/issues/160) Computation module - Add message to inform if all upstream indicators are going to be computed (case of inter-dependent indicators)
* [#164](https://github.com/un-fao/calipseo-shiny/issues/164) Make individual modules generic
* [#170](https://github.com/un-fao/calipseo-shiny/issues/170) LBN - adjust digit number of statistical indicators

**Module enhancements**

_Individuals_

* [#174](https://github.com/un-fao/calipseo-shiny/issues/174) Individual Overview - Restructure visual and content to make the module more generic
* [#176](https://github.com/un-fao/calipseo-shiny/issues/176) Implement IS_FISHER and IS_FISHER ACTIVE query and apply them in individuals_overview
* [#179](https://github.com/un-fao/calipseo-shiny/issues/179) Refactor Individuals list based on vessels list

_Vessels_

* [#177](https://github.com/un-fao/calipseo-shiny/issues/177) Refactor vessel breakdown to vessel overview
* [#180](https://github.com/un-fao/calipseo-shiny/issues/180) Enable Stats breakdowns even with no map is available

## New features

**Core new features**

* [#157](https://github.com/un-fao/calipseo-shiny/issues/157) Computation module -  add support for triggering upstream indicators in cascade 
* [#161](https://github.com/un-fao/calipseo-shiny/issues/161) Computation module -  add capability to release staging indicators in cascade if a toplevel indicator is released
* [#165](https://github.com/un-fao/calipseo-shiny/issues/165) Create config file for LCA
* [#171](https://github.com/un-fao/calipseo-shiny/issues/171) Create generic widget module for sunburst chart
* [#172](https://github.com/un-fao/calipseo-shiny/issues/172) Create generic widget module for pyramid chart
* [#173](https://github.com/un-fao/calipseo-shiny/issues/173) Create generic widget module to display table with wide view

**Module new features**

* [#167](https://github.com/un-fao/calipseo-shiny/issues/167) LBN - Add statistical indicator to compute GFCM Task I
* [#158](https://github.com/un-fao/calipseo-shiny/issues/158) LBN - Add statistical indicator to compute GFCM Task II.1
* [#159](https://github.com/un-fao/calipseo-shiny/issues/159) LBN - Add statistical indicator to compute GFCM Task II.2
* [#169](https://github.com/un-fao/calipseo-shiny/issues/169) LBN - Add statistical indicator to compute GFCM Task III
* [#168](https://github.com/un-fao/calipseo-shiny/issues/168) LBN - Add statistical indicator to compute FAO report

**New R dependencies**

* `sortable` --> [#171](https://github.com/un-fao/calipseo-shiny/issues/171)

# **calipseo-shiny [v1.3.0](https://github.com/un-fao/calipseo-shiny/releases/tag/v1.3.0) - 2022-02-02**

## Enhancements

**Core enhancements**

* [#143](https://github.com/un-fao/calipseo-shiny/issues/143) Improve units of measures handling / conversion
* [#144](https://github.com/un-fao/calipseo-shiny/issues/144) Systematize use of CATCH_QUANTITY_LIVE_WEIGHT_EQUIVALENT for target quantity field
* [#146](https://github.com/un-fao/calipseo-shiny/issues/146) Make the computation module generic (initially done for TTO)
* [#147](https://github.com/un-fao/calipseo-shiny/issues/147) Use computation module (statistics storage) for Artfish module
* [#152](https://github.com/un-fao/calipseo-shiny/issues/152) Computation module needs to trigger changes for dependent modules
* [#153](https://github.com/un-fao/calipseo-shiny/issues/153) Computation module - refactor periods handling (to check actual file existence)
* [#155](https://github.com/un-fao/calipseo-shiny/issues/155) Use ASFIS species / species groups from fdiwg repository instead of RefData

## New features

**Core features**

* [#150](https://github.com/un-fao/calipseo-shiny/issues/150) Computation module - enable external store for storing computation results
* [#154](https://github.com/un-fao/calipseo-shiny/issues/154) Computation module - need to be permissive for visualizing statistics (staging/release)

**Module features**

* [#142](https://github.com/un-fao/calipseo-shiny/issues/142) New module for SUR - export to CWP RH / WECAFC-FIRMS RDB formats
* [#148](https://github.com/un-fao/calipseo-shiny/issues/148) LBN - Add statistical indicator to compute Artfish estimates by fleet segment

**Miscs**

* [#145](https://github.com/un-fao/calipseo-shiny/issues/145) Introduce dotenv package for easier switch between local instance configs

**New R dependencies**

* lubridate --> [#142](https://github.com/un-fao/calipseo-shiny/issues/142)
* units --> [#143](https://github.com/un-fao/calipseo-shiny/issues/143)
* measurements --> [#143](https://github.com/un-fao/calipseo-shiny/issues/143)


# **calipseo-shiny [v1.2.0](https://github.com/un-fao/calipseo-shiny/releases/tag/v1.2.0) - 2022-11-03**

## Corrections

**Core corrections**

* [#128](https://github.com/un-fao/calipseo-shiny/issues/128) Vessel-info vesselfinder returns less variables

**Module corrections**

_Individual Breakdown and List_

* [#133](https://github.com/un-fao/calipseo-shiny/issues/133) Modify list of items used like fisher/non fisher roles

_Vessels - list / details_

* [#137](https://github.com/un-fao/calipseo-shiny/issues/137) Modify query to search fishing type of vessel

_Logbook trips_

* [#118](https://github.com/un-fao/calipseo-shiny/issues/118) Logbook trips-select inputs do not respond

_Vessel details_

* [#122](https://github.com/un-fao/calipseo-shiny/issues/122) Vessel QA-handle vessels with no license

## Improvements

**Core enhancements**

* [#127](https://github.com/un-fao/calipseo-shiny/issues/127) VesselFindeR - add type to restrain search to fishing vessels

**Module enhancements**

_Individual Info_

* [#129](https://github.com/un-fao/calipseo-shiny/issues/129) Add information about age and entity document of individu profil card

_Individual List_

* [#126](https://github.com/un-fao/calipseo-shiny/issues/126) Add dropdown list for filter individuals based on fishery roles

* [#131](https://github.com/un-fao/calipseo-shiny/issues/131) Use INFO function

_Individual Breakdown_

* [#130](https://github.com/un-fao/calipseo-shiny/issues/130) Add dropdown list for filter individuals based on fishery roles

_Individual Quality Assessment_

* [#134](https://github.com/un-fao/calipseo-shiny/issues/134) Add quality information for gender and educational level

_Logbook details_

* [#136](https://github.com/un-fao/calipseo-shiny/issues/136) Force to organize years and connect dots in chronological order on plot 

_Vessel list_

* [#119](https://github.com/un-fao/calipseo-shiny/issues/119) Vessel-list enable vessel list table combine with license permit table with no data

_Vessel details_

* [#123](https://github.com/un-fao/calipseo-shiny/issues/123) Vessel-info make an expection for Vessel Operational Status for dominica

## New features

**Core features**

* [#141](https://github.com/un-fao/calipseo-shiny/issues/141) New strategy to catch and dissiminate currency preference use to store data 

* [#140](https://github.com/un-fao/calipseo-shiny/issues/140) New strategy to catch and dissiminate weight unit preference use to store data 

**Module features**

* [#120](https://github.com/un-fao/calipseo-shiny/issues/120) New module for individuals QA
* [#121](https://github.com/un-fao/calipseo-shiny/issues/121) New module for individuals breakdown
* [#124](https://github.com/un-fao/calipseo-shiny/issues/124) Individual breakdown: Breaking down educational level by gender
* [#125](https://github.com/un-fao/calipseo-shiny/issues/125) New module for individuals details
* [#132](https://github.com/un-fao/calipseo-shiny/issues/132) New module for individuals overview

# **calipseo-shiny [v1.1.3](https://github.com/un-fao/calipseo-shiny/releases/tag/v1.1.3) - 2022-07-13**

## Corrections

**Module corrections**

_Artfish method (summary by fishing units)_

* [#117](https://github.com/un-fao/calipseo-shiny/issues/117) bugs in calculation break the "By fishing unit' module  


# **calipseo-shiny [v1.1.2](https://github.com/un-fao/calipseo-shiny/releases/tag/v1.1.2) - 2022-06-24**

## Corrections

**Module corrections**

_Logbook validation (Suriname)_

* [#110](https://github.com/un-fao/calipseo-shiny/issues/110) Logbooks validation / SQL - add inclusion of fishery products - **Fix regression with SQL**

# **calipseo-shiny [v1.1.1](https://github.com/un-fao/calipseo-shiny/releases/tag/v1.1.1) - 2022-06-22**

## Enhancements

**Module enhancements**

_Fishing trips_

* [#115](https://github.com/un-fao/calipseo-shiny/issues/115) Fishing trips - detail by vessel - need to round (2 digits) quantities

_Logbook validation (Suriname)_

* [#110](https://github.com/un-fao/calipseo-shiny/issues/110) Logbooks validation / SQL - add inclusion of fishery products
* [#116](https://github.com/un-fao/calipseo-shiny/issues/116) Logbook validation (Suriname) - implement RD-DD+1 rule for fishing trip duration

## Corrections

**Module corrections**

_Logbook overview_

* [#111](https://github.com/un-fao/calipseo-shiny/issues/111) Logbooks overview - CI intervals with normal and student dists

_Logbook details_

* [#113](https://github.com/un-fao/calipseo-shiny/issues/113) Logbooks - details - download buttons do not work in "By landing site" tab tables


# **calipseo-shiny [v1.1.0](https://github.com/un-fao/calipseo-shiny/releases/tag/v1.1.0) - 2022-05-12**

## New features

## Enhancements

**Module enhancements**

_Vessels - list / details_


* [#96](https://github.com/un-fao/calipseo-shiny/issues/96) Adopting a function to determine vessel license validity across vessel list module and vessel info module
* [#97](https://github.com/un-fao/calipseo-shiny/issues/97) Refractoring Vessel list module-moving from using column indexes to column names
* [#98](https://github.com/un-fao/calipseo-shiny/issues/98) Using the gicon calipseo function to handle glyphicon icons in vessel list module
* [#99](https://github.com/un-fao/calipseo-shiny/issues/99) Refractoring Vessel info module-moving from using column indexes to column names

_Logbook validation (Suriname)_

* [#107](https://github.com/un-fao/calipseo-shiny/issues/107) Rename module for more clarity on business processes (validation, SQL generation) vs. upload
* [#108](https://github.com/un-fao/calipseo-shiny/issues/108) Increase validation rules for Logbook upload modules

## Corrections

**Core corrections**

* [#67](https://github.com/un-fao/calipseo-shiny/issues/67) Routes do not work systematically
* [#100](https://github.com/un-fao/calipseo-shiny/issues/100) vessel license permits data not accurate

** Module corrections**

_Individuals -list_

* [#91](https://github.com/un-fao/calipseo-shiny/issues/91) individuals list - Wrong SQL join with reg_entities

_Vessels - details (info)_

* [#92](https://github.com/un-fao/calipseo-shiny/issues/92) Vessel-info-module Number-of-license-infobox-display-more-counts
* [#93](https://github.com/un-fao/calipseo-shiny/issues/93) Vessel-info-module Removing extra column name from dataframe
* [#94](https://github.com/un-fao/calipseo-shiny/issues/94) Vessel-info-module Vessel Operational Status infobox throws error when invalide registration number is input
* [#95](https://github.com/un-fao/calipseo-shiny/issues/95) Vessel-info-module vessel characteristics tab throws error when invalide registration number is input
* [#101](https://github.com/un-fao/calipseo-shiny/issues/101) VesselFindeR returns unstandard data without image link for some vessels

**Miscs**

* [#106](https://github.com/un-fao/calipseo-shiny/issues/106) Fix logbook SQL generation function for Suriname logbook data

# **calipseo-shiny  [v1.0.0](https://github.com/un-fao/calipseo-shiny/releases/tag/v1.0.0) - 2022-04-22**

## New features

**Core features**

* [#6](https://github.com/un-fao/calipseo-shiny/issues/6) Prepare Dockerfile for calipseo-shiny
* [#29](https://github.com/un-fao/calipseo-shiny/issues/29) Add capacity for internal module to be loaded
* [#17](https://github.com/un-fao/calipseo-shiny/issues/17) Add R function to load country profile from DB
* [#32](https://github.com/un-fao/calipseo-shiny/issues/32) i18n multi-lingual support - base skeleton for i18 app labels
* [#49](https://github.com/un-fao/calipseo-shiny/issues/49) Apply i18n English ('en') terms to all existing modules
* [#41](https://github.com/un-fao/calipseo-shiny/issues/41) Faciliate the set-up of local shiny configs
* [#55](https://github.com/un-fao/calipseo-shiny/issues/55) i18n multi-lingual support - retrieval of DB i18n labels
* [#57](https://github.com/un-fao/calipseo-shiny/issues/57) Switch to RMariaDB driver instead of RMySQL
* [#61](https://github.com/un-fao/calipseo-shiny/issues/61) Inherit country params
* [#62](https://github.com/un-fao/calipseo-shiny/issues/62) Create 'HAS_REGMANGT' R variable based on country-specific parameter
* [#68](https://github.com/un-fao/calipseo-shiny/issues/68) Externalize package dependencies to json file
* [#75](https://github.com/un-fao/calipseo-shiny/issues/75) Add version/date footer for the calipseo-shiny app
* [#84](https://github.com/un-fao/calipseo-shiny/issues/84) Improve country's logo handling
* [#89](https://github.com/un-fao/calipseo-shiny/issues/89) Refactor shiny module server calls from 'callModule' to 'moduleServer'

**Module features**

_Vessels - list_

* [#80](https://github.com/un-fao/calipseo-shiny/issues/) Vessel list - Add a column for License status

_Vessels - details (info)_

* [#14](https://github.com/un-fao/calipseo-shiny/issues/14) Vessel Details module - Vessel image fetching/display from Vessel finder
* [#15](https://github.com/un-fao/calipseo-shiny/issues/15) Vessel Details module - add catches sub tab 'Breakdown by species'
* [#21](https://github.com/un-fao/calipseo-shiny/issues/21) Vessel Details module - add indicators
* [#24](https://github.com/un-fao/calipseo-shiny/issues/24) Vessel Details module - Apply generic function to display advanced species linechart
* [#25](https://github.com/un-fao/calipseo-shiny/issues/25) Vessel Details module - add catches sub tab 'Breakdown by species group'
* [#31](https://github.com/un-fao/calipseo-shiny/issues/31) Vessel Details module - Licenses tab
* [#45](https://github.com/un-fao/calipseo-shiny/issues/45) Vessel Details module - add vertical tab 'Fishing trips'
* [#46](https://github.com/un-fao/calipseo-shiny/issues/46) Vessel Details module - implement vessel characteristics history
* [#66](https://github.com/un-fao/calipseo-shiny/issues/66) Vessel Details module - add info box for license status

_Vessels - QA (checks)_

* [#71](https://github.com/un-fao/calipseo-shiny/issues/71) Vessel QA module -New module
* [#73](https://github.com/un-fao/calipseo-shiny/issues/73) Vessel QA module - Add tab on vessel characteristics
* [#74](https://github.com/un-fao/calipseo-shiny/issues/74) Vessel QA module - vessels ports - switch to a single table for countings
* [#77](https://github.com/un-fao/calipseo-shiny/issues/77) Vessel QA module - Add tab for counting vessels with expired license for current year
* [#78](https://github.com/un-fao/calipseo-shiny/issues/78) Vessel QA module - Add tab for counting vessels with unknown operational status
* [#86](https://github.com/un-fao/calipseo-shiny/issues/86) Vessel QA module - Add tab for counting vessels with/without activity 

_Individuals - list_

* [#69](https://github.com/un-fao/calipseo-shiny/issues/69) Individuals list - new core module inception

_Logbooks - overview_

* [#4](https://github.com/un-fao/calipseo-shiny/issues/4) Logbooks - Overview - Add statistical timeseries as linechart

_Logbooks - trips_

* [#44](https://github.com/un-fao/calipseo-shiny/issues/) New Trip Monitoring Module

_Logbooks - data upload_

* [#5](https://github.com/un-fao/calipseo-shiny/issues/5) Logbooks - Data upload module (new)

_Artfish_

* [#42](https://github.com/un-fao/calipseo-shiny/issues/42) New module for Artfish statistical methodology
* [#40](https://github.com/un-fao/calipseo-shiny/issues/40) R Functions in support of Artfish methodology / statistical computation
* [#56](https://github.com/un-fao/calipseo-shiny/issues/56) Apply i18n DB labels to ArtFish module
* [#58](https://github.com/un-fao/calipseo-shiny/issues/) Apply i18n English ('en') terms to Artfish modules

**Utilities**

* [#2](https://github.com/un-fao/calipseo-shiny/issues/2) R function in support of Suriname logbooks data integration
* [#12](https://github.com/un-fao/calipseo-shiny/issues/12) R functions in support of Lebanon FLOUCA data integration
* [#13](https://github.com/un-fao/calipseo-shiny/issues/13) R function to fetch free information from Vessel Finder
* [#27](https://github.com/un-fao/calipseo-shiny/issues/27) Compute Confidence Intervals (percentiles 2.5 and 97.5) associated to data series mean
* [#50](https://github.com/un-fao/calipseo-shiny/issues/50) Extend shinydashboard 'infoBox' function for more flexibility

## Enhancements

**Core enhancements**

* [#16](https://github.com/un-fao/calipseo-shiny/issues/16) Evaluate needs to add 'shinydashboardplus' to improve user-friendliness
* [#28](https://github.com/un-fao/calipseo-shiny/issues/28) Load ASFIS reference dataset enriched with ISSCAAP groups at app starting
* [#83](https://github.com/un-fao/calipseo-shiny/issues/83) Improve country's logo handling
* [#48](https://github.com/un-fao/calipseo-shiny/issues/48) Reduce size (in particular height) of vertical tab titles

**Module enhancements**

_Home_

* [#7](https://github.com/un-fao/calipseo-shiny/issues/7) Home module - Improve UI dynamicity
* [#63](https://github.com/un-fao/calipseo-shiny/issues/63) Home module | Display vessel-related info boxes only when HAS_REGMANGT is TRUE

_Vessels - list_

* [#10](https://github.com/un-fao/calipseo-shiny/issues/10) Vessels - Register module improvements

_Vessels - details (info)_

* [#11](https://github.com/un-fao/calipseo-shiny/issues/11) Vessel Details module - UI refactoring
* [#20](https://github.com/un-fao/calipseo-shiny/issues/20) Test 'shinydashboardplus' for vessel identity card
* [#36](https://github.com/un-fao/calipseo-shiny/issues/36) Vessel Details module - apply different background color vessel operational status info box
* [#38](https://github.com/un-fao/calipseo-shiny/issues/38) Vessel Details module - additional information (vessel characteristics) to put in vessel identity card
* [#39](https://github.com/un-fao/calipseo-shiny/issues/39) Vessel Details module - enrich vessel identity card 'Info' tab
* [#47](https://github.com/un-fao/calipseo-shiny/issues/47) Vessel Details module - Add warning on 'catches' and 'fishing trips' report for artisanal vessels
* [#52](https://github.com/un-fao/calipseo-shiny/issues/52) Vessel Details module - remove page title
* [#60](https://github.com/un-fao/calipseo-shiny/issues/60) Extent vessel owners list to target companies
* [#72](https://github.com/un-fao/calipseo-shiny/issues/72) Vessel Details module - switch from js_render_for_license_table to native R shiny implementation
* [#81](https://github.com/un-fao/calipseo-shiny/issues/81) Vessel Details module - add explicit logs on main code runs

_Vessels - breakdown_

* [#8](https://github.com/un-fao/calipseo-shiny/issues/8) Vessels - Breakdown - UI improvements

_Logbooks - overview_

* [#22](https://github.com/un-fao/calipseo-shiny/issues/22) Logbooks - Overview - Convert kgs to tons
* [#26](https://github.com/un-fao/calipseo-shiny/issues/26) Logbooks - Overview - Layout improvement for species / species group
* [#34](https://github.com/un-fao/calipseo-shiny/issues/34) Logbook overview lineplot Function - add capability to include summary table
* [#35](https://github.com/un-fao/calipseo-shiny/issues/35) Logbooks - Overview -  Simplify UI
* [#70](https://github.com/un-fao/calipseo-shiny/issues/70) Improve Logbook overview

_Linechart module (internal)_

* [#23](https://github.com/un-fao/calipseo-shiny/issues/23) Factorize generic function(s) to display statistics as linechart with shinydashboardPlus
* [#43](https://github.com/un-fao/calipseo-shiny/issues/43) Generic line_chart module - set a landscape view for PDF data export


## Corrections

**Core corrections**

* [#9](https://github.com/un-fao/calipseo-shiny/issues/) Fix hrefs to shiny module relative paths
* [#18](https://github.com/un-fao/calipseo-shiny/issues/) Add missing URL params for modules without paging

**Module corrections**

_Vessels - list_

* [#87](https://github.com/un-fao/calipseo-shiny/issues/87) Vessel-list enabling all the vessels with valid license permits display as intended

_Vessels - details (info)_

* [#1](https://github.com/un-fao/calipseo-shiny/issues/1) SUR - Vessel info fail for some vessels
* [#51](https://github.com/un-fao/calipseo-shiny/issues/51) vesselFindeR doesn't work anymore
* [#53](https://github.com/un-fao/calipseo-shiny/issues/53) Vessel Details module - fix typos
* [#59](https://github.com/un-fao/calipseo-shiny/issues/59) Vessels details - Check that data is properly filtered by vessel / aggregated
* [#76](https://github.com/un-fao/calipseo-shiny/issues/76) License status infobox broken
* [#85](https://github.com/un-fao/calipseo-shiny/issues/85) Vessel details - Issue with vessel history (when no data?)

_Vessels - QA (checks_

* [#88](https://github.com/un-fao/calipseo-shiny/issues/88) Vessel QA-vessel license tab not having the right counts
* [#90](https://github.com/un-fao/calipseo-shiny/issues/90) Vessel QA-vessel activity tab not having the right counts

_Logbooks - overview_

* [#3](https://github.com/un-fao/calipseo-shiny/issues/3) Logbooks - Overview - Check accuracy of 'Logbook Reporting ratio'

