# Project status

## December 29, 2026 classroom photo review

Reviewed five classroom PDFs for Weeks 2–6 alongside Assignments 2–3, the module prompts and the text lecture notes. Week 3 p. 19 shows centered moving-average endpoint values 18.8125 and 20.5625, now used by the Seasonal Decomposition calculation without a separate option. Week 4 pp. 7–8 and 29 support the Box–Pierce Q statistic and the residual white-noise check. Box–Jenkins retains the input-series ACF and PACF and reports the residual series, residual ACF and Q test. The standalone residual PACF, histogram, information criteria and conditional forecast intervals were removed. Automatic model orders compare the selected training error at a fixed differencing order with shared assessment periods. Weeks 5–6 support the existing aggregate planning methods.

All six clean-session R test suites passed. The desktop check verified both endpoint values, automatic MAD, the Q statistic table, input-series correlation plots, the residual check and the two-column forecast output. The ARIMA reference of 78.81 is a fixed-coefficient example. The different Densepack costs in the two source sets are recorded in `REQUIREMENTS.md`.

## December 29, 2026 From-to Chart assignment check

The Assignment 4 From-to Chart highlights the largest positive movement costs within the cost matrix. All ties are highlighted and totals are kept outside that comparison. Zero-cost inputs return a zero total and an empty ranked table. The separate ranked table and numeric CSV export remain available.

The course example retained the total of 4,801.20 and the highlighted cost of 900. The desktop browser check verified the highlight after sorting, excluded totals in a tied case, checked the CSV and displayed the zero-cost case. All six R suites and the desktop sidebar and planning comparison checks passed.

## December 29, 2026 guidance on data load

Dashboard, Data, Forecasting and Aggregate Planning now display method suggestions when the required demand inputs are available. Forecasting previews the next period using a chronological comparison or a short-series moving average. Aggregate Planning recommends a starting strategy using demand per working day and leaves the cost ranking in its full comparison. Either workspace can select its suggestion without replacing the data or running the configured calculation.

All six R suites passed in a clean R 4.6.0 session. Desktop browser checks verified the initial CSV and XLSX loads, a synthetic sample, preservation after a failed replacement, imports from the shared dataset and application of both suggestions. A second desktop check ran every one of the 11 Forecasting and eight Aggregate Planning methods and checked their outputs. The English capabilities guide covers the five modules and shared workflow.

## December 29, 2026 calculation workspace correction

Forecasting and Aggregate Planning keep their editable calculation workspace mounted and display it for every method route through Shiny. Changing methods keeps the input data, updates the selected method, and invalidates results from the preceding calculation. The calculation panels do not rely on the navigation script moving their contents. Forecast plots use prediction intervals only when a method returns forecast standard errors, so seasonal factors remain separate from interval data.

The desktop browser check opened and ran each of the 11 Forecasting methods and eight Aggregate Planning methods. It verified populated result tables on every route, forecast charts and Box–Jenkins coefficients, the Densepack LP benchmark, and the transportation optimum. A separate regression check used the previous navigation script and opened working Holt and LP screens. The six R suites passed, including a repeat of the Forecasting suite after the plot correction.

## December 29, 2026 sidebar revision

Forecasting and Aggregate Planning expose their grouped course methods in the sidebar. Opening a method selects it in the module workspace. Single-method analysis and automatic comparison are available inside the workspace, with shared input data retained when changing methods. Facility Layout, Facility Location and Inventory Planning retain their grouped method navigation.

All six R suites passed. The 1440 px desktop browser check covered all five expandable module groups, method navigation, method selection from the workspace, both comparison flows, forecast transfer, LP and transportation outputs, and representative results in the remaining modules.

## December 29, 2026 submission revision

The submission contains the five requested planning modules. The Learning Curve starter and the superseded standalone Moving Average workspace were removed. The Moving Average calculation remains in Forecasting. Forecasting and Aggregate Planning each open directly to their inputs and offer **Choose one method** and **Compare methods** in the same workspace. The methods retain the groups from Assignments 2 and 3. Forecasting displays MAD, MSE and MAPE and includes Box–Jenkins diagnostics for Box–Jenkins methods. The classroom fixed-coefficient ARIMA exercise remains in numerical verification.

Data combines upload, sample selection and preview. Standard column headers are detected during module imports. A file with ambiguous headings prompts for the relevant columns on that import screen. The dashboard offers four shared synthetic demand series. Forecasting offers those series, a synthetic Box–Jenkins series and seven course examples. Aggregate Planning offers three synthetic demand profiles and four course examples.

Chrome verified the revised routes and absence of the removed navigation, sample selection, recognized and ambiguous headers, CSV and Excel import, monthly forecast dates, ARIMA diagnostics, both recommendation workflows, and transfer from Forecasting to Aggregate Planning at 1440 and 390 px. All six R test suites passed from the revised delivery folder. Its ZIP and folder match across 59 files, with 44 checksum-verified manifest entries and 57 dependencies. The scope and academic verification for Assignments 1–5 are recorded below and in [Requirements](REQUIREMENTS.md#submission-checklist). Publication is an account-side action. Republishing an existing Posit Connect Cloud content item can reuse its public share URL. [Posit deployment guide](https://docs.posit.co/connect-cloud/how-to/r/shiny-r.html#deploy-from-github) · [Posit sharing settings](https://docs.posit.co/connect-cloud/user/share/)

## December 29, 2026 Inventory Planning and release review

One Inventory Planning menu delivers ABC Analysis, EOQ and Reorder Point, EPQ, All-Units Quantity Discount and Single-Period Newsvendor. The pages accept editable inputs, CSV and XLSX imports, downloadable templates and selected-table CSV exports. The plots respond to hover or tap. EOQ and EPQ can display a selectable number of cycles. See the [submission checklist](REQUIREMENTS.md#submission-checklist) and [release instructions](README.md#submit-and-publish-manually).

| Method | Expected course or independently calculated result | Verified output |
|---|---|---|
| ABC, Inventory Deterministic Demand PDF p. 51 | Annual value 47,935. With the approved threshold crossing rule and defaults 80/95, A/B/C counts 4/6/5. The slide's split uses the cumulative share after items two and six. | All dollar values and both classification splits matched. The workbook import preserved leading-zero item codes. |
| EOQ, PDF p. 18 | Lot 75 and annual inventory cost 1,124.10 | Matched using whole-unit lot and zero lead time for the worked cost example. |
| EOQ long lead, PDF pp. 26–28 | Lot 200, one-month cycle, two outstanding orders, inventory position 500 and on-hand 100. The shorter test uses inventory position 100 and no outstanding orders. | Matched both. The exact 2-cycle test gave position 400, shelf stock 0 before receipt and 200 after it. Weekly and working-day conversions also passed. |
| EPQ, PDF p. 35 | Slide shows 745. The formula gives 745.356. With the required ceiling, lot 746 gives peak stock 559.5, uptime 0.0746 and downtime 0.2238 years. | Matched the unrounded and rounded calculations. Rejected production at the demand rate. |
| All-units discounts, PDF p. 41 | Candidate lots 400, 500 and 1,000. Minimum annual cost 198.10 at 500 units. | Matched all candidates and costs. A separate bound test limited a candidate to 99 when the next tier starts at 100. |
| Discrete Newsvendor, Inventory Uncertain Demand PDF pp. 15 and 19 and Nahmias PDF p. 291 | Target 15 copies and order 9 if six are already available. F(15) = 41/52. | Matched. Checked zero order when starting with excess stock and rejection of bad probabilities. |
| Normal Newsvendor, Inventory Uncertain Demand PDF p. 16 | Slide shows 15. The normal quantile is about 15.220; the approved ceiling gives 16. | Matched the quantile and displayed a 16-unit policy with recomputed expected mismatch cost. |

Chrome checked all five Inventory Planning pages at 1440 and 390 px, workbook and CSV inputs, leading zeros, row operations, policy changes, invalid costs, interactive chart inspection and downloads. All six R test suites passed from the delivery folder with R 4.6.0 and `--vanilla`. The folder and ZIP contain 61 matching files. The manifest lists 46 checksum-verified runtime files and 57 CRAN dependencies. The package inventory check passed in the local installed R library. Account-side deployment and an external share link are the remaining owner actions.

## Facility Location phase review

Facility Location provides course examples, editable tables, live factor ranking, site and contour plots, Weiszfeld iteration details, and separate full-demand and partial-sales allocation policies. References below use file page numbers from `Week_Facility_Location.pdf`.

| Method | Expected | Verified output |
|---|---|---|
| Weighted Factor Rating, p. 8 | Ronald's Playhouse 6.8, The Neighborhood 6.5, Sesame Street 5.9 | Matched and checked percentage weights and invalid totals. Browser edits changed the recommendation immediately. |
| Break-even, pp. 20–21 | Bowling Green at 2,000 units, 150,000. Optimal-site changes at 1,000 and 2,500. | Matched. Checked duplicate and parallel lines, shared optima and a single-site case. |
| Distance measures, p. 11 | Euclidean √6,100, rectilinear 110, Chebyshev 60 | Matched all three. |
| Load-distance, pp. 13–14 | Lima leads at 590. All site totals 810, 920, 660, 690 and 590 in course input order. | Matched. Euclidean calculation checked separately by exact square-root totals. |
| Centre of gravity and squared-distance gravity, pp. 17 and 42 | Customer center (7,504/607, 5,572/607). University center (1,555/204, 2,198/204). | Matched both centers and the expanded squared-distance objective. |
| Weighted median, pp. 24 and 28–29 | Five suppliers (5, 4), cost 105. Two suppliers give the full rectangle [5, 20] × [10, 30]. | Matched optimum and intervals. A zero-load point did not shorten the optimal region. |
| Weiszfeld, pp. 42–44 | First step near (7.895, 11.431). Final point near (8.621, 11.907), cost about 1,427.8. | Matched at source precision. Separate tests checked coincident optimal and nonoptimal starts and iteration exhaustion. |
| Rectilinear minimax, pp. 38–40 | Endpoints (1.5, 15.5) and (12, 5), worst-case distance 17. | Matched both endpoints and the distance. |
| Iso-cost contours, pp. 31–36 | At level 115, O5 is outside (132), O6 is on the contour (115) and O7 is inside (114). | Matched all candidate costs and regions. |
| Allocation, pp. 49–50 | Seattle under partial sales, profit 56,500, unfilled demand 200. Derived full-demand check requires more than one facility. | Matched profit and shortage. Full demand with one facility was infeasible. Two facilities served all 900 units at independently calculated cost 7,800. |

Five R suites passed on R 4.6.0. Chrome checked all eleven calculation pages at 1440 px. At 390 px it checked factor edits, break-even, Weiszfeld, contours and both allocation policies, alongside the Facility Layout navigation and assignment regression. The regenerated deployment manifest contains 37 verified runtime files and 57 dependencies. Account-side Posit deployment remains pending.

## Facility Layout phase review

The shared Shiny app now includes a Facility Layout workspace with course examples, editable CSV inputs, CSV/XLSX matrix import for ROC, result and step downloads, and visualizations. Assignment 4 centroid exchange and geometric CRAFT have separate pages. COFAD and PLANET appear as lecture concepts. Course reference pages below are numbered by PDF position in `Week_Facility_Layout.pdf`.

| Method | Expected | Verified output |
|---|---|---|
| From-to, pp. 9–11 | Total 4,801.20. Largest cells 900, 720 and 570. | All four values matched. |
| REL and routings, pp. 8 and 12–13 | Burgers–Fries X. A→C 44, B→D 42, D→E 42. Two backward routes account for 44 moves. | Matched the relationship, flows and backward moves. |
| ROC, pp. 23–24 | Cells M1/M3 with P1/P3 and M2/M4 with P2/P4. | Matched. A separate fixture found the single exceptional operation under the specified cell boundaries. |
| Hungarian, pp. 27–36 | Punch press→B, Grinder→A, Lathe→C, Welder→D. Cost 114. | Matched. Tested extra locations with dummy rows and a blocked infeasible assignment. Thirty small seeded cases agreed with independent permutation enumeration. |
| Centroid-only pairwise exchange, Assignment 4 and PDF pp. 42–45 data | Initial 3,050. First best centroid swap A–C predicts 2,715. | Both matched. All six first-round swaps were shown. The centroid-only search finished at 2,655. |
| Geometric CRAFT, pp. 42–48 | Actual 3,050 → 2,810 → 2,530, with first predicted 2,715. | Matched after recalculating from the course rectangles. The tests also exercised a missing unequal-area redraw and footprint validation. |
| QAP, p. 37 | Synthetic three-site fixture gives cost 17 after checking all six assignments. | Exact cost 17 with the stated assignment. A nine-site fixture checked the heuristic integration. |
| ALDEP, pp. 49–50 | With a two-cell sweep, A fills 14 cells and B fills 8 in the depicted pattern. | Matched the full grid. The illustrative A relationship gives 64 points. |
| CORELAP, pp. 8 and 51 | TCR 11, 11, 21, 19, 18, 18 from the confirmed symmetric chart. A supplied 7-point position outranks a 3-point position. | Both matched. Course position-score calculation remains unspecified. |
| Relationship and block scoring, pp. 52–56 | Order D6–D5–D7–D2–D4–D1–D3. Scores 125 and 133. | Matched the order and both scores using the confirmed D1–D4 rating. |
| FMS, p. 61 | Synthetic fixture limits throughput to 5 jobs per time unit at the lathe. | Matched. The zero-visit machine had no capacity limit. |

Chrome verified all twelve calculation pages at 1440 px and From-to, ROC, geometric CRAFT and block scoring at 390 px. The browser checks covered the two file types, worksheet selection, manual matrix validation, subsequent input changes, downloads, diagrams and related navigation. The Forecasting and Aggregate Planning browser regressions passed. R 4.6.0 passed all four test suites. The regenerated manifest contains 32 checksum-verified runtime files and 57 dependencies. [Source decisions](REQUIREMENTS.md#source-decisions-and-open-questions)

## December 28, 2026 Step 2 update

Forecasting accepts regular monthly Excel dates and generates future labels on the matching calendar schedule. The Box–Jenkins details identify the transformed series, mean or differencing, and AR and MA terms. They show course MA signs alongside the fitted estimates. Aggregate Planning has aligned per-period original and whole-worker results, a transportation comparison with feasibility and cost gaps, and LP formulation details with objective coefficients, decisions and constraint values. The shared Bootstrap interface uses teal accents and distinct success and error colors on its existing neutral surfaces. Aggregate comparison plots stack at narrow widths. Decision and comparison tables use four decimal places for display and preserve calculation precision in exports.

| Validation | Expected | Observed |
|---|---|---|
| Calendar workbook fixture | Four actual Excel dates from January through April 2026, followed by a May 1 forecast | May 1, 2026. The R suite also checks leap-year month ends, anchored dates, weekly dates and rejection of a missing month. |
| Box–Jenkins notation, Week 2 PDF p. 21 | The course `b` coefficient is the negative of the R MA estimate | Matched on seeded MA, ARMA and ARIMA fits. The numeric course fitting series needed for AR, MA and ARMA remains unavailable. |
| Densepack LP, Nahmias PDF pp. 177–181 | Displayed reference cost 379,292.22 | 379,291.92 at the supplied productivity precision. The displayed decisions and rates independently reconstruct the solver cost. Equality residuals and bound slacks passed. |
| Transportation, Week 3–4 PDF pp. 17–18 using chronological routes and the listed rates | 450,160 Northwest, 448,080 optimum, difference 2,080 | All three values matched. With insufficient capacity, the comparison retained the failure status and left cost gaps blank. |
| Whole-workforce comparison, Module 2 §5.4 and Document 6 PDF p. 8 | Per-period original and rounded values, recalculated costs and preserved rounded infeasibility | Verified with the Densepack browser case and a fractional-workforce R case. The period comparison CSV pairs the original and rounded columns. |

R 4.6.0 passed the Phase 0, forecasting and aggregate tests. Chrome covered desktop and 390 px mobile widths, the Excel workflow, method selections and automatic recommendations, forecast transfer, LP details, independently scrollable wide tables and CSV exports. `rsconnect::writeManifest()` captured 57 dependencies from the installed environment and all 26 runtime file checksums matched. The sandbox could not retrieve the CRAN index. Posit Connect Cloud and the RStudio GUI were outside this local verification. See the [remaining academic checks and submission items](REQUIREMENTS.md#december-28-scope-and-submission-checklist).

## December 28, 2026 baseline review

At the end of Step 1, the application code and deployment manifest matched the reviewed pre-update version. The workspace backup covers 72 files outside the runtime work area and passed archive integrity and byte-for-byte source checks. The [submission checklist](REQUIREMENTS.md#december-28-scope-and-submission-checklist) records the sources, confirmed gaps and decisions for upcoming phases.

### Features to preserve and regression-check

- The shared Bootstrap navigation, collapsible sidebar, dashboard cards, English labels, session isolation and Learning Curve.
- The dashboard sample, module method examples, manual row editing, CSV/XLSX import, worksheet and column mapping, and shared dataset selection.
- Forecasting manual method selection, independently selectable parameter optimization, rolling evaluation, automatic comparison and recommendation, diagnostics, and exports.
- Aggregate Planning manual selection, automatic comparison and recommendation, historical productivity, workforce rounding and checks, transportation results, family allocations and exports.
- Explicit transfer of a chosen forecast into editable planning periods. Verify the receiving workflow alongside the independent manual planning workflow.

### Verification performed

The current app launched in a clean R 4.6.0 process. `test_phase0.R`, `test_forecasting.R` and `test_aggregate.R` passed. Chrome passed the current desktop and 390 px mobile workflow checks, including example loading, manual row edits, CSV and Excel paths, method selection and comparison, ARIMA diagnostics, forecast transfer, planning LP, transportation, family allocation, and CSV downloads. All 26 manifest file checksums match. The source audit did not run algorithms from the unimplemented modules.

| Baseline check | Expected reference | Observed |
|---|---|---|
| Ordinary and weighted moving average, next forecast | Wallace dataset, Week 2 PDF pp. 8–9, 16 and 15.3333 | 16 and 15.3333 |
| Simple exponential smoothing, period 3 | Nahmias Chapter 2, PDF pp. 99–100, 205 | 205 |
| Holt MAD | Week 2 PDF p. 13, 39.30 printed. Correct-period rounded forecast recomputation, 41.27625 | 41.27738 from unrounded model values. Source discrepancy open. |
| Quick seasonal method | Week 2 PDF p. 15, 16.05 / 12.15 / 13.775 / 17.10 / 23.05 | Matches all five values |
| Seasonal decomposition illustration | Nahmias Chapter 2 PDF pp. 111–113, 12.93 / 25.35 / 34.81 / 24.45 | 12.94106 / 25.36342 / 34.76433 / 24.45947. The differences are within the existing tolerance for rounded source values. |
| Winters sixth-step forecast | Nahmias Chapter 2 PDF pp. 117–118, approximately 37.94 | 37.94849 |
| AR, MA, ARMA, ARIMA | Numerical reference from `stats::arima` on seeded data, plus the fixed-coefficient ARIMA exercise from Nahmias PDF p. 129 | Coefficients and forecasts match. The fixed-coefficient example gives 78.808 at assumed zero innovation. Course-solved fit coverage remains open. |
| Densepack Chase and Level | Nahmias Chapter 3, PDF pp. 163–168. Chase rounded workers 267 / 182 / 342 / 315 / 621 / 910, Level rounds up to 411 | Matches both workforce references |
| Densepack LP | Nahmias Chapter 3 PDF pp. 177–181 and Week 3–4 PDF pp. 19–20, 379,292.22 at displayed precision | 379,291.92 using the supplied productivity coefficient |
| Level 3 Mixed plan cost | Week 3–4 PDF p. 17, 127,000 shown. Including listed holding charges gives 130,500 | 130,500. Source discrepancy open. |
| Northwest Corner, cheapest cell, optimal transportation | Week 3–4 PDF pp. 17–18. Independently recomputed chronological totals at stated rates, 450,160 and 448,080 | Northwest Corner 450,160 and optimal 448,080. A separate benchmark confirms cheapest-cell-first can be above the optimum. |
| Square-root allocation | Week 3–4 PDF pp. 20–21 supply the formula and bounds. Synthetic fixture allocates 60 units as 10 / 20 / 30. | 10 / 20 / 30. No complete course-solved numeric fixture identified. |

The tests ran through Rscript and Chrome. RStudio's GUI and account-side Posit Connect Cloud publication were outside this baseline verification.

**December 2, 2026 · Phases 0–2 available in the local application.**

## Earlier foundation and planning milestones

- The dashboard presents direct CSV and Excel upload and sample dataset choices under the Production Planning System name. Interface and charts use a monochrome palette.

- English-only Shiny and Bootstrap 5 workspace with a collapsible sidebar, expandable module groups, dashboard shortcuts, active page and dataset status header, and help pages.
- Registry entries and pages for Forecasting, Aggregate Planning, Facility Layout, Facility Location, Deterministic Inventory Control and Stochastic Inventory Control.
- Session-local data management with CSV and XLSX import, worksheet selection, interactive preview, missing-value and type summaries, time-series column mapping, a synthetic sample, replacement and clearing.
- Integration of the instructor template's Learning Curve and Moving Average models. Moving Average supports its original Excel workflow and the shared dataset mapping. Calculations reject incomplete demand and retain the original time order.
- Course source traceability, deployment exclusions and documented steps for RStudio and manifest generation.
- Forecasting includes the eleven Assignment 2 methods, editable or imported series, bounded optimization, chronological validation, original-scale ARIMA forecasts, correlograms and CSV/PNG downloads.
- Aggregate Planning includes the Assignment 3 heuristics, continuous and integer LP options, transportation methods, and bounded family allocation. A forecast can be staged in one workspace and explicitly imported into the other.

## Earlier verification

- Passed the full R test suite on R 4.6.0 and 4.6.2, including app construction and Shiny session lifecycle tests. Statically checked 63 unique routes across 10 registry entries, valid landing routes, and distinct stationary Moving Average and Box–Jenkins MA routes.
- Passed base R tests for sample and CSV imports, UTF-8 with BOM, quoted multiline fields, leading-zero identifiers, missing values, broken record widths, invalid bytes, duplicate and blank headers, supported types and demand mapping. Tested Excel cell normalization with numeric, mixed and date/time values.
- Passed known-answer tests for Moving Average forecasts and error measures and for Learning Curve unit times. An independent review matched the original template calculations on 25 seeded demand series and all 40 Learning Curve slider rates.
- Tested the running Shiny application in Chrome. Desktop and mobile navigation, the sidebar, CSV import, selecting a sheet from a two-sheet XLSX workbook, preview, mapping, starter outputs, clearing, and separation between sessions passed.
- Generated the manifest with rsconnect under R 4.6.0. Verified the dependency and file lists and compared the bundled application files against the manifest checksums.
- Passed the current forecasting, aggregate and Phase 0 R suites. In the browser, verified spreadsheet worksheet selection, CSV upload, editing and row operations, automatic analysis, diagnostics, forecast transfer, exports, charts and mobile navigation. See the [validation report](IMPLEMENTATION_REPORT.md).
- Read the four assignments, Project Setup, the instructor template, distinct lecture notes, the textbook contents and relevant sections, and supplementary inventory exercises. Visually checked representative inventory tables, formulas and charts.

## Current limitations

- The full textbook Box–Jenkins fitting series is unavailable. The fixed-coefficient forecast is verified in the test suite using the published coefficients and an explicit last innovation. The application estimates nonseasonal ARIMA orders from the chosen series.
- The differencing heuristic screens trend and autocorrelation. It does not return a formal unit-root test result. The profile and diagnostics show the evidence available for each series.
- RStudio launch and deployment inside the course's Posit Connect Cloud account remain unverified. The application was launched locally with Rscript.

## Next task

Upload the extracted release contents to the intended Group 5 repository root. Publish from the appropriate branch on Posit Connect Cloud and verify the public link from a phone or signed-out browser.
