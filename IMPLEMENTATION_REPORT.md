# Production Planning System implementation and validation

The Group 5 release contains all five assigned planning modules. This report records the original Forecasting and Aggregate Planning implementation. The December revisions, later modules, source benchmarks and submission checks are in the [Project Status](PROJECT_STATUS.md) and [Requirements](REQUIREMENTS.md).

## Source Analysis

Assignments 2 and 3 were read in full. Assignment 1 and Project Setup establish module integration and release structure. Week 2 Forecasting and Weeks 3–4 Aggregate Planning lecture notes and Nahmias, sixth edition, Chapters 2 and 3 guided the formulas and examples. The independent review checked relevant tables and equations against the PDF images. [Requirements and documented discrepancies](REQUIREMENTS.md)

The aircraft, Wallace Garden Supply, quick seasonal factors, centered moving average and Winters examples have enough inputs to reproduce their selected calculations. The textbook ARIMA illustration provides fitted coefficients and final observations. The full estimation history was unavailable. The family-allocation source provides the formula and constraints, with a synthetic benchmark in the test suite.

## Forecasting Implementation

The module calculates Moving Average, Weighted Moving Average, Simple Exponential Smoothing, Quick and Dirty Seasonal Factors, Holt, centered moving-average decomposition, additive and multiplicative Winters, AR, MA, ARMA and ARIMA. The workbook and shared-dataset paths use the same validation and editable period and demand columns.

Automatic comparison recalibrates each model on expanding chronological prefixes. Methods use the same origins and step horizons, with held-out MAD, MSE or MAPE for ranking. Smoothing minimizes the configured error over bounded candidates. Moving-average window searches use common scoring periods. Weighted averages search normalized nonnegative weights. Box–Jenkins estimates coefficients by maximum likelihood and compares the selected fitting error at a fixed differencing order on common training periods. Users can inspect and reuse the selected configuration manually.

Initialization can use manual states or a regression on the initial baseline. Winters uses two complete cycles for regression initialization. Seasonal decomposition follows the classroom example by filling centered averages at both ends. Box–Jenkins shows coefficients and ACF/PACF for the input series and the differenced series when applicable. The residual series, residual ACF and Box–Pierce Q test support the classroom white-noise check.

The primary forecast chart, comparison, correlograms, calculation tables and accuracy output have download controls. Forecast transfer stages a copy of future values, method and horizon. Planning inputs change only when the receiving workspace explicitly imports the forecast.

## Aggregate Planning Implementation

The module calculates Chase, Level, Mixed Plan, continuous and integer workforce LP, North-West Corner, Cheapest Cell First, optimal transportation and bounded square-root allocation. The input table supports independently supplied demand, working days and periods. Historical productivity divides total output by total worker-days. Unit costs and capacity controls feed the equations directly.

Level and Mixed Plan use net requirements and cumulative productive days. A rounded-up plan recomputes production, staffing, inventory and costs. LP options govern actual solver constraints. If fixed whole-workforce recourse fails, the application displays the failure or an ending-target relaxation alongside constraint checks. Transportation distinguishes period production from opening inventory and unused capacity. It excludes procurement from future periods for earlier demand.

Recommendation ranks feasible workforce plans on comparable cost assumptions. The fixed-capacity transportation models carry separate model scope and an optimality gap when the optimizer returns a feasible result. Plan results include period costs, cost totals, workforce and production charts, and cumulative production versus cumulative net demand.

## Technical Delivery

New calculation and data files separate forecasting models, optimization, examples, aggregate balances, transportation and family allocation. Shared workspace components support editable tables, upload mapping and downloads. Both modules are registered in the existing app. The only new runtime dependency is lpSolve. Run instructions, the R test commands and deployment notes are in the [README](README.md).

The application started successfully under R 4.6.0. The manifest was generated from the installed packages and records 57 dependencies. The release archive includes the root entry point, deployable code, CSS and JavaScript, the synthetic sample, tests and English project documentation.

## Quality Assurance

- Forecast benchmarks include Wallace Moving Average 16.00, Wallace Weighted Moving Average 15.3333, aircraft SES period 3 of 205, the aircraft Holt fitted trajectory with MAD about 41.28, and the lecture quick seasonal profile. The decomposition and Winters tests reproduce the rounded source results to the documented tolerance.
- The fixed-coefficient ARIMA example gives 78.808 for a zero previous innovation. Fitted AR, MA, ARMA and ARIMA results were compared with `stats::arima` and its prediction output. Tests also compare ACF/PACF values, validate held-out predictions against future-data perturbation, and check zero-actual MAPE.
- Densepack numeric checks include its six rounded Chase worker counts, constant Level workforce of 411 when rounded, and the lecture LP objective within tolerance of 379,292.22. The Level 3 lecture plan uses 12, 12, 7, 7, 1, 1 workers and costs 130,500 including carrying inventory. The corrected no-backorder transportation optimum is 448,080. An independent review checked the integer family allocator against exhaustive enumeration in 250 seeded cases.
- All three R test suites passed. The final Chrome run passed method navigation, editable observations and row operations, Excel sheet selection, planning CSV import, shared data, ARIMA diagnostics, both automatic comparison workflows, forecast transfer, CSV downloads, cumulative charts, product-family allocation, mobile layout, and the existing Facility Layout placeholder. Earlier smoke tests exposed table layout and excessive redraw issues. Both were corrected before the passing run.
- RStudio's GUI and a new Posit deployment were outside the local verification. The module uses a documented heuristic for differencing rather than a formal stationarity test. The available Box–Jenkins estimator is nonseasonal.

## Project Status

- The workspace and shared data tools are retained for the five assigned modules.
- Phase 1 has the Forecasting calculation and interaction paths described above.
- Phase 2 has the Aggregate Planning calculation and interaction paths described above.
- The December release adds Facility Layout, Facility Location and Inventory Planning. The final release uses one Inventory Planning menu and the five assigned inventory methods.
