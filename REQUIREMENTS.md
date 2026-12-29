# Academic requirements

Assignment requirements take precedence over Project Setup for academic scope. Lecture notes and the sixth-edition Nahmias textbook guide the formulas and examples. Detailed implementation and published-example verification belong to each approved calculation phase.

## December 29 data-loading guidance

The user requested a method suggestion at data load and an English PDF describing all five modules. The Forecasting preview uses the existing methods and chronological comparison from `Module_1_Forecasting.md` §2.4 and §3.2–3.3. It uses standard settings and one-step MAD, with a 120-observation cap and a moving-average fallback for three to seven observations. Automatic seasonal screening is limited to regular monthly dates. The full method settings and comparison remain available. Aggregate Planning proposes a starting strategy based on demand per working day using the Chase and Level approaches from `Module_2_Aggregate_Planning.md` §4.1. Its existing cost and feasibility ranking requires the planning inputs and a completed comparison. Guidance does not change the input dataset or run a full planning optimization.

## Classroom photo review for Forecasting and Aggregate Planning

Page references count pages in the submitted PDF files. The classroom photos supplement Assignments 2–3, the two module prompts and the text lecture notes.

| Source | Evidence and application decision |
|---|---|
| `Ppc 2hafta_261028_142753.pdf` pp. 1–7, 9–14 and `341 3hafta_261006_180259.pdf` pp. 1–16 | Moving averages, weighted averages, smoothing, least-squares initialization and Holt. Assignment 2 excludes a standalone regression module. |
| `341 3hafta_261006_180259.pdf` pp. 17–30 | Quick seasonal factors, decomposition and Winters. Page 19 explicitly averages the two nearest interior CMAs at each end. In the eight-quarter example, the first and last two CMAs are 18.8125 and 20.5625. Use this step directly in decomposition. Week 2 lecture PDF p. 5 describes additive and multiplicative seasonal patterns. |
| `Ppc 4hafta_261115_165137.pdf` pp. 5–8, 14–22, 26–29 | Sample ACF/PACF, differencing, maximum-likelihood or least-squares parameter estimation, and evaluation of residuals for white noise. The classroom statistic is Box–Pierce Q. The app retains an input-series ACF/PACF, a residual series and ACF, and the Q test when usable. Residual PACF, the residual histogram, additional information criteria and the 80%/95% forecast interval columns were removed during the review. The automatic order search uses the assignment's MAD, MSE or MAPE on a common training range. Historical fit scores and chronological comparison scores are separate. |
| `Ppc 5hafta_261115_191947.pdf` pp. 9–21 | Costs, Chase, Level, Hybrid, productivity K and cumulative net demand. These support the current heuristic plans and cost comparisons. |
| `Ppc 6hafta_261115_200916.pdf` pp. 12–22 | Transportation and Northwest Corner, LP decisions and costs, whole-worker recalculation, integer versus fractional plans, and square-root disaggregation. The existing chronological transportation assumptions and course-prompt comparison are recorded below. |

The Week 4 worked ARIMA forecast on pp. 28–29 is 78.81 from supplied coefficients. The fixed-coefficient check returns 78.808 before rounding. The fitted series used to estimate those coefficients is unavailable. The existing fitted ARIMA uses the documented no-drift convention for differenced models. Week 6 p. 19 displays a Densepack LP cost of 379,320.90. The implemented benchmark uses the previously reviewed inputs and obtains 379,291.92. The review did not adopt different numeric input assumptions from the new photo example.

## Assignment 1 — Application structure and existing modules

| Requirement | Application area |
|---|---|
| Start from the course Shiny template and run locally in RStudio. | Root application and workspace |
| Place each module script in `R/`, register its UI and server by matching ID in `app.R`, and retain the root manifest. | Registry and module files |
| Verify the added module with data, regenerate the manifest when dependencies change, and verify the authorized Connect Cloud deployment. | Local testing and release workflow |
| Moving Average appears under Forecasting, as required by Assignment 2. | Forecasting → Stationary Series |

Project Setup uses the Learning Curve to demonstrate the starter template. The instructor excluded it from the submitted app, as confirmed by the user on December 29. Moving Average is available within Forecasting and accepts workbook and CSV inputs. Its numeric validation reports missing observations.

[Instructor's Shiny template](https://github.com/monurkaraman/production_planning_group0)

## Assignment 2 — Forecasting

| Requirement | Module area | Status |
|---|---|---|
| Moving Average | Stationary Series | Tested |
| Weighted Moving Average | Stationary Series | Tested |
| Simple Exponential Smoothing | Stationary Series | Tested |
| Quick and Dirty seasonal factors | Stationary Series | Tested |
| Holt double smoothing | Trend Series | Tested |
| Seasonal decomposition with moving averages | Seasonal Series | Tested |
| Winters' method | Seasonal Series | Tested |
| AR, MA, ARMA and ARIMA with coefficients, forecasts and ACF/PACF | Box–Jenkins Models | Tested |
| Excel, CSV and series selection | Forecasting import and editable observations | Tested |
| Manual parameters and bounded automatic calibration | Forecast Configuration | Tested |
| Forecasts, plot, MAD, MSE and MAPE | Forecast Results and Historical Accuracy | Tested |
| Regression and manual initialization | SES, Holt and Winters | Tested |
| English interface and code | Forecasting | Implemented |

Assignment 2 uses regression for initialization. The stationary moving-average forecast and the stochastic MA process have separate entries in the method selector.

## Assignment 3 — Aggregate Planning

| Requirement | Module area | Status |
|---|---|---|
| Zero-inventory chase | Heuristic Plans | Tested |
| Constant-workforce level | Heuristic Plans | Tested |
| Mixed plan with selectable change periods | Heuristic Plans | Tested |
| LP and overtime, idle time and subcontracting switches | Aggregate Planning LP Model | Tested |
| Regular, overtime and subcontract sources | Transportation Tableau | Tested |
| North-West Corner | Transportation Method | Tested |
| Cheapest Cell First | Transportation Method | Tested |
| Optimal transportation allocation | Transportation Method | Tested |
| Product family square-root allocation | Disaggregation | Tested |
| Upload and edit period names, demand and working days | Periods and import controls | Tested |
| Hiring, firing, holding, regular-time, overtime and subcontract costs and inventory/workforce inputs | Plant and Cost Inputs | Tested |
| Enter K or compute weighted historical K | Productivity Configuration | Tested |
| Period workforce, hires, layoffs, production, inventory and cost lines | Plan Results and Cost Analysis | Tested |
| Cumulative production versus cumulative net demand chart | Plan Results | Tested |
| Recalculate the rounded-up workforce plan and compare costs | Fractional vs. Whole Workforce | Tested |
| English interface and code | Aggregate Planning | Implemented |

The assignment describes cheapest-cell-first as optimal. The greedy method can produce a feasible starting plan with a higher cost than the optimum. The registry includes its own page and a separate optimizer page for Phase 2.

## Academic conventions confirmed for Phases 1 and 2

- Forecasting uses Week 2 PDF pages 8–18 and Nahmias Chapter 2, printed pages 64–103. The stationary moving average repeats the latest window mean at every future step. The weighted method recursively uses each forecast as the next input.
- The Holt aircraft example matches the displayed one-step predictions. Recomputing their mean absolute deviation gives about 41.28. The lecture's 39.3 summary does not match those predictions and actuals.
- Seasonal decomposition fills missing centered averages at each end using the two nearest usable averages. The Week 3 classroom photo PDF p. 19 shows the same step as the worked example in Nahmias.
- Winters regression uses only the initial two complete cycles. Manual initial factors reproduce the course example.
- Box–Jenkins estimates coefficients by maximum likelihood. The automatic order search compares the selected forecast error at a fixed differencing order over shared training periods. The differencing suggestion screens the early autocorrelation and trend. The classroom residual check uses Box–Pierce Q and the residual ACF.
- Aggregate planning uses Week 3–4 PDF pages 5–21 and Nahmias Chapter 3, printed pages 133–157. Full production with rounded-up workers can exceed the exact ending target. The feasibility check reports the gap. The solver can use idle capacity when enabled.
- The Oldies and Level 3 slides omit displayed inventory costs from the cited totals. Applying the input holding cost to every ending inventory, including terminal inventory, gives 222,000 and 130,500 respectively. The transportation lecture uses mixed subcontracting amounts and a future-to-past allocation. Applying stated costs and chronological routes gives 448,080 at optimum.
- The family allocation minimizes annual setup cost at a fixed aggregate lot. The square-root factor is based on setup cost times annual usage. Holding cost has already informed the aggregate lot and is outside this objective. The course material provides the formula and bounds. The numerical family fixture is synthetic.

## Assignment 4 — Facility Layout and Facility Location

| Requirement | Module area |
|---|---|
| Enter trips and distances, multiply by cost per distance, report row and column totals and grand total, and highlight the highest cells. | Facility Layout → From-to Chart highlights every movement cell tied for the largest positive cost in the matrix and also provides a ranked cost table. |
| Solve machine-to-location assignments using Hungarian method, with forbidden pairs, dummy machines as needed, and total assignment cost. | Facility Layout → Assignment Model |
| Evaluate each pairwise centroid exchange with rectilinear flow-distance cost, apply the best improving exchange, repeat, and record every candidate and cost in every iteration. | Facility Layout → Pairwise Exchange |
| Calculate weighted site scores and rankings. | Facility Location → Weighted Factor Rating |
| Plot site cost lines, find crossover volumes and identify the lowest-cost site at a chosen volume. | Facility Location → Break-Even Analysis |
| Calculate candidate load-distance scores using either metric and calculate the centre of gravity. | Facility Location → Load-Distance and Centre of Gravity |
| Show sorted coordinates and cumulative weights for the rectilinear weighted median. Start Euclidean Weiszfeld iterations at the gravity solution and show each iteration. | Facility Location → Rectilinear Minisum and Euclidean Minisum |

Use the assignment's centroid-swap CRAFT variant. The lecture's fuller CRAFT example includes geometric restrictions and recomputes centroids after layout exchanges. Keep those assumptions explicit when using it as a benchmark. Centre of gravity minimizes the weighted sum of squared Euclidean distances. Weiszfeld targets the sum of weighted Euclidean distances.

## Earlier course inventory source map

| Area | Scope and source |
|---|---|
| Deterministic inventory | EOQ, cycle time, cost sensitivity, reorder point with known lead time, finite-production EPQ, all-units and incremental discounts, ABC classification. Week 8, PDF pp. 3–17, and Nahmias §§4.5–4.7. |
| Deterministic multi-item | Carload pricing, resource-constrained lot sizes with budget or space, and single-machine rotation cycles with setup times. Week 10, PDF pp. 1–5, supplementary Inventory Problems I, and Nahmias §§4.8–4.9. |
| Stochastic inventory | Continuous and discrete newsvendor, continuous review `(Q, R)` with backorders or lost sales, Type I cycle service and Type II fill rate, safety stock with fixed or random lead time, and periodic-review `(s, S)`. Week 11, PDF pp. 1–15, and Nahmias §§5.3–5.6. |

The table records topics found in the original sources. Module 5 §§1–7 defines the current Inventory Planning implementation scope. ABC classification also appears in Week 8 and Nahmias §5.7.

## Source locations

- Assignment 1 and Project Setup pages document the template setup, namespacing, manifest and release procedure. First-week lecture notes cover the learning curve on PDF pp. 9–10.
- Week 2 and Nahmias Chapter 2 cover forecasting, with worked examples and method-specific initialization.
- Weeks 3–4 and Nahmias Chapter 3 cover aggregate plans, transportation and disaggregation.
- Week 7 introduces facility design. Week Facility Layout and Week Facility Location provide dedicated worked examples in addition to Nahmias Chapter 10.
- The two Week 1 PDFs have the same SHA-256 hash. The two Week 11 PDFs also have the same SHA-256 hash.

Representative formulas, graphs and examples were checked visually in the inventory notes. Inventory Problems I supplies examples for EOQ with lead time and shelf life (Q1), EPQ with setup and finite production capacity (Q2–Q3), all-units and incremental vendor pricing (Q4), and budget-constrained orders (Q5). Use the exercise constraints and independently calculated outputs when turning those examples into tests.

## December 28 scope and submission checklist

For this update, apply the five module prompts first, then assignment instructions, and then lecture slides for methods and notation. Use Nahmias only for worked examples and verification. PDF page numbers below count pages in the file, independent of the numbers printed on slides.

| Status | Submission item | Source |
|---|---|---|
| Present | Root `app.R`, namespaced module files in `R/`, one common menu and five required planning modules. | Assignment 1 steps 5–12, Project Setup slides 3, 9 and 11–13, Assignments 2–5 |
| Verified locally | Root `manifest.json` generated for the final five-module release with an explicit list of app code, web assets, sample and templates. | Assignment 1 steps 10, 13 and 15, Project Setup slides 3 and 14 |
| Present | English interface, source code and README with package, installation and run instructions. Update the README to describe all approved modules and the group. | Assignments 2, 3 and 5, all module prompts, Project Setup slide 3, current brief |
| Delivered | `install_packages.R`, `production_planning_group_5.Rproj`, `www/` assets, synthetic starter data, method examples and seven downloadable input templates. | Module 5 §6, current brief |
| Verified locally | Forecasting and Aggregate Planning review fixes are implemented. Course-solved data remain unavailable for the three Box–Jenkins estimation checks listed below. | Module 1 §§2–3, Module 2 §§4–5, Assignments 2–3, Document 6 PDF pp. 1–8 |
| Verified locally | Facility Layout and Facility Location methods, tables, plots and examples are available in the application. | Modules 3–4, Notes_261228_173916.pdf pp. 1–2, Assignment 4 |
| Verified locally | One Inventory Planning menu covers ABC, EOQ/reorder point, EPQ, all-units discount and Newsvendor. It includes calculation details, recommendations, rounded costs, interactive plots, templates and CSV results. | Module 5 §§1–7, Assignment 5 DOCX, Assignment 5 short prompt PDF pp. 1–2 |
| Verified locally | Keep course materials, private data and local tooling out of GitHub and the deployment manifest. Ignore rules cover the PDF and Office files and the five supplied Markdown prompts. The runtime manifest uses an explicit file list. | Current brief, Project Setup slides 10–14 |
| Verified locally | The release includes a source-linked validation record, test suites and desktop and mobile checks. Source fitting data and course example limitations are recorded in project status. | Current brief and Module 5 §7 |
| User action | Confirm the repo name and group membership. Setup calls the template repository `production_planning_group0` and the group convention `production_planning_group_x`. The provided group repository is named `Production_Plannig_Group_5`. Any repository change requires separate user approval. | Project Setup slides 5–6 |
| User action | Select the GitHub repository and `main` branch in Connect Cloud, publish `app.R`, verify the public app, and keep both links. | Assignment 1 steps 14–16, Project Setup slides 7–9 and 15 |

The Assignment 1 screenshots illustrate the workflow. The reviewed instructions do not specify a separate screenshot or report submission. The validation record and README address the current brief. Assignment 1 shows `demand_example.xlsx` in the screenshots. The workbook itself is absent from the workspace, so its displayed forecast of 253.67 has not been reproduced.

### Review findings and implemented fixes

| Area | Evidence | Planned correction |
|---|---|---|
| Forecasting calendar dates | `forecast_input()` rejected the valid monthly sequence 2026-01-01, 2026-02-01 and 2026-03-01. The current check compares elapsed days. The existing YYYY-MM test passes. | Identify an unambiguous monthly date sequence and advance it by calendar month. Keep checks for duplicate, missing and genuinely irregular periods. |
| Forecasting model explanation | The Box–Jenkins panel shows estimated coefficients and the centered model equation, with R's MA sign convention. Week 2 PDF p. 21 uses the opposite sign notation. The required model interpretation can be clearer. | Display the course notation alongside the equivalent fitted R coefficients, and identify differences, the estimated mean and innovations. Retain diagnostics and the existing recommendation workflow. |
| Forecasting academic validation | Core time-series tests pass. AR, MA and ARMA lack a reproduced course-solved numeric benchmark. Current tests use synthetic series and compare against `stats::arima`. The ARIMA exercise reproduces a fixed-coefficient calculation but the complete estimation series is unavailable. | Retain the synthetic regression tests, add source-supported fixtures only where enough data exist, and report any remaining gaps explicitly. |
| Aggregate Planning comparison | The original and rounded-up results exist. The UI shows a side-by-side summary and a separate collapsible period table. Module 2 §5.4 and Document 6 PDF p. 8 call for the plans side by side. | Show period-aligned original and rounded workforce, production, inventory and costs in the same view. Keep the current feasibility flags and original results. |
| Aggregate Planning transportation | All three results are available in Automatic Comparison. The manual optimal-method page shows the selected tableau and cost but gives no direct comparison with the two initial allocations. | Make the three outcomes visible from the optimal-method result, including unsuccessful initial allocations and cost gaps for feasible results. |
| Aggregate Planning LP | The solver reports results and feasibility. The result view shows three balances and a constraint count. It does not present the full objective, variable definitions and applicable bounds called for in Module 2 §4.2. | Display the modeled objective and active constraints in the calculation details. Keep the existing solver and infeasibility reporting. |
| Responsive design | Shared cards and navigation passed the current desktop and 390 px checks. | Apply a brighter accessible accent palette to the existing layout. Recheck both widths and horizontal scrolling within wide tables. |

Step 2 implemented the calendar, notation, plan comparison, transportation, LP and presentation changes in this table. For full dates, the forecast uses a calendar-month interval when the observations follow the same day-of-month rule, including a common month-end rule. Otherwise it checks the elapsed-day interval. For Box–Jenkins, the displayed course MA coefficient `b` from Week 2 PDF p. 21 is the negative of the fitted R coefficient. Both representations give the same forecasts. The source-solved estimation gap remains listed in [project status](PROJECT_STATUS.md#december-28-2026-step-2-update).

### Source and example map for the new modules

| Module | Required topics and source checks |
|---|---|
| 3 – Facility Layout | From-to cost and rankings, PDF pp. 9–11, sample total 4,801.20 and largest cell 900. REL chart and routing, pp. 7–8 and 12–13, including A→C 44. Layout types and ROC, pp. 14–25. Hungarian method, pp. 27–36, optimum 114 per hour plus assignment-specific forbidden and dummy cases. Assignment 4 centroid exchange and optional full CRAFT use distinct rules. The full CRAFT example, pp. 42–48, moves from 3,050 to 2,530, and its first candidate check is 2,715. QAP, p. 37. ALDEP, pp. 49–50, first two areas 14 and 8 squares. CORELAP and relationship diagrams, pp. 51–54. Adjacency scores 125 and 133, pp. 55–56. COFAD and PLANET are conceptual in the prompt unless the procedure is supplied. FMS bottleneck, p. 61. Source is `Week_Facility_Layout.pdf` and Module 3. |
| 4 – Facility Location | `Week_Facility_Location.pdf` p. 8 weighted rating winner 6.8, p. 11 three distances 78.1, 110 and 60, p. 14 best candidate Lima at 590, p. 17 gravity near (12.4, 9.2), pp. 20–21 break-even transitions at 1,000 and 2,500 cases, pp. 24–30 weighted median and optimal intervals, pp. 31–36 contour at 115, pp. 38–40 minimax objective 17 and an optimal segment, pp. 42–44 squared-distance gravity and Weiszfeld near (8.621, 11.907), pp. 49–50 location-allocation example, p. 51 international factors. Use Module 4 for required controls and handle a zero distance in Weiszfeld once the course convention is confirmed. |
| 5 – Inventory Planning | `Hafta10-12_Inventory_Deterministic_Demand.pdf` p. 51 ABC classification, pp. 18 and 26–28 EOQ and long lead time, p. 35 EPQ, pp. 39–41 all-units discount including Q = 500 and annual cost 198.10. `Hafta13-14_Inventory_Uncertain_Demand.pdf` pp. 11, 15–16 and 19 Newsvendor, including 15 discrete units and an order for 9 with opening stock 6. Use one Inventory Planning module. Incremental discounts, iterative penalty-cost (Q, R), service policies and (s, S) are outside the approved Module 5 scope. |

Reviewed the five prompts, all Assignment DOCX files, the short Assignment 5 PDF, Project Setup, Document 6, the lecture and exercise PDFs, and the relevant examples in Nahmias Chapters 2–5 and 10. The notes scan was read visually on pp. 1–2 and p. 3 is blank. Assignment 4, Week 1, Week 11, Facility Layout and Facility Location have identical duplicate files. The original sources remain local.

### Source decisions and open questions

1. **Holt and Aggregate Planning reference discrepancies.** The Step 2 approval accepted the recomputed chronology and costs as the test reference. Week 2 PDF p. 13 uses 39.30 for Holt MAD. Its error column compares an observation with a forecast updated using that observation. Chronologically aligned predictions give 41.27738. Week 3–4 PDF pp. 15 and 17 show totals 221,000 and 127,000. Including the displayed applicable holding costs gives 222,000 and 130,500. On pp. 17–18 the transportation subtotals use 480,000 for 960 units despite a 140 unit cost, and the alternative tableau includes backward allocation. Current chronological results at the stated rates are 450,160 for Northwest Corner and 448,080 for the optimum. Assignment 3 names Cheapest Cell First as optimal. Module 2 §4.3 and Document 6 PDF p. 6 specify the initial-solution role and a separate optimum.
2. **Facility Layout.** The user approved full geometric CRAFT and independently checked synthetic examples for QAP and FMS. CRAFT follows PDF pp. 41–48 by checking adjacency or equal area, predicting centroid exchanges and recalculating centroids from verified footprints. Unequal-area exchanges accept a complete user-supplied redraw, as the lecture presents the new shape graphically and gives no general redrawing formula. The user approved O for Counter Service–Drive-up from PDF p. 8 over the inconsistent TCR listing on p. 51. Applying the p. 51 numeric weights to the symmetric p. 8 chart gives Counter Service 18. The user approved I for D1–D4 from p. 56 to resolve the duplicate I/O entry on p. 53. ALDEP uses the p. 50 sweep and p. 49 A/E priorities, with user-supplied fallback and optional seeded choices. CORELAP follows the p. 51 ranking and first-department area tie-break. Any further department ties use an explicit user priority. The user enters placing ratings for candidate positions because the course materials do not define that calculation.
3. **Facility Location.** The user approved two allocation policies. Full demand imposes shipment equalities and minimizes opening plus transportation cost. Partial sales uses demand caps and maximizes sales revenue less opening and transportation cost, reproducing the one-plant result in PDF pp. 49–50. The user approved a modified Weiszfeld update for a coincident iterate. If the norm of the vector of weighted unit directions to noncoincident points is at most the combined coincident weight, the iterate satisfies the optimality condition. Otherwise the update blends the ordinary update based on noncoincident points with the current point using the ratio of the coincident weight to that norm. This extends the zero-distance case noted on PDF p. 43.
4. **Inventory.** The user approved moving an item into the next ABC class when its cumulative percentage exceeds the cutoff. Equality remains in the earlier class. Default cutoffs are 80% and 95%. The class split in deterministic PDF p. 51 uses lower cutoffs; its reported split is reproduced using the unrounded cumulative shares after the second and sixth items as thresholds. The user approved the prompt's upward rounding with printed slide results recorded for comparison. EPQ and normal Newsvendor therefore use 746 and 16 for the operating lot and stock target of those examples. Time conversion uses 52 weeks, 12 months and the entered working days per year. Inventory position includes the pipeline and remains separate from shelf stock. If a receipt and reorder coincide at an exact cycle multiple, the displayed shelf stock is zero before receipt and one lot after receipt. Rounded reorder points may create a fractional physical-stock buffer in the continuous demand model, which is included in holding cost.

### Submission checklist

- [x] Deliver the Group 5 RStudio project with `app.R`, separate module files in `R/`, `www/`, root `manifest.json`, `.gitignore`, installer and English README. Assignment 1 steps 5–15 and Project Setup slides 3 and 9–14.
- [x] Include Moving Average, shared inputs, grouped sidebar methods for Forecasting and Aggregate Planning, recommendations within their workspaces, and forecast transfer. Assignments 2–3 and the update brief.
- [x] Include Facility Layout, Facility Location and Inventory Planning, with editable inputs, samples, calculations and the specified methods. Assignments 4–5 and Modules 3–5.
- [x] Include sample data and seven downloadable templates, and support the required workbook and CSV workflows. Assignment 5 PDF pp. 1–2 and Module 5 §6.
- [x] Package English usage and validation documentation, source references, and executable R tests. The reviewed assignment instructions use screenshots as walkthroughs. The current brief requests a source-backed validation record.
- [x] Exclude the course PDFs, assignment files, prompt Markdown files, private data and local runtime files from the public package. Current brief and Project Setup slides 10–14.
- [ ] Owner uploads the extracted contents to the Group 5 repository, publishes or republishes `app.R` from the intended branch on Posit Connect Cloud, and submits the source and public app URLs. Assignment 1 steps 14–16 and Project Setup slides 7–9 and 15.
