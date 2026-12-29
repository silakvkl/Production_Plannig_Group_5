# Development roadmap

Phase 0 passed local runtime acceptance and the GitHub release archive is ready. Connect Cloud deployment is pending.

Phases 1 and 2 contain the Assignment 2 and 3 calculation engines, the integrated workspaces, and academic benchmark tests. See [project status](PROJECT_STATUS.md) for the exact validation coverage and open items.

The December update completed the source audit and backup and revisions to all five planning modules. The submission removes the Learning Curve starter, combines data upload and preview, and offers synthetic samples. Expandable module menus present course method groups, with comparisons available within Forecasting and Aggregate Planning. [Submission checklist and source decisions](REQUIREMENTS.md#submission-checklist)

The data-loading update adds a first-pass method suggestion for recognized demand data and in each of the two demand workspaces. The capabilities guide documents inputs, methods and outputs across all five modules. [Data-loading guidance](REQUIREMENTS.md#december-29-data-loading-guidance)

The final Week 2–6 classroom review confirmed the Forecasting and Aggregate Planning method groups. Seasonal Decomposition applies the endpoint rule shown in class. The Box–Jenkins results follow the classroom ACF/PACF and residual-check workflow. [Classroom photo review](REQUIREMENTS.md#classroom-photo-review-for-forecasting-and-aggregate-planning)

| Phase | Completion criteria |
|---|---|
| 0 · Application Framework and Architecture | Verify the English Shiny workspace, desktop and mobile navigation, CSV and workbook loading, worksheet selection, preview, input-column selection, replacement and isolated sessions. Generate the manifest from installed dependencies. |
| 1 · Forecasting | Deliver all Assignment 2 methods and shared/manual/example inputs. Support method-specific parameters and automatic optimization, regression or manual initialization, and rolling chronological comparison without leakage. Verify MAD, MSE, MAPE, ACF/PACF where relevant, intermediate calculations, forecasts and plots against checked course examples. Keep the Moving Average workbook workflow working. |
| 2 · Aggregate Planning | Implement heuristic, LP, transportation and square-root disaggregation methods. Support period editing, K calculation, optional forecast transfer and independent manual inputs. Compare feasible strategy costs and fractional vs recomputed whole-worker plans. Verify the cumulative production and net demand plot and reproduce expected costs for course examples. |
| 3 · Facility Layout | Delivered flow and REL analysis, routing conversion, ROC, constrained Hungarian assignments, centroid exchanges, geometric CRAFT, QAP, ALDEP, CORELAP, relationship and block scoring, and FMS. The From-to Chart highlights maximum movement costs directly in the cost matrix. See the phase verification for source conventions and user-supplied geometry and ratings. |
| 4 · Facility Location | Delivered and checked live factor ranking, volume ranges, distance metrics, load-distance, weighted gravity, weighted medians, Weiszfeld including coincidences, minimax, iso-cost contours and both location-allocation policies. |
| 5 · Inventory Planning | Delivered ABC, EOQ and reorder point, EPQ, all-units quantity discounts, and Newsvendor under one menu. The phase closes with input templates, validated imports, policy calculations, interactive plots, CSV exports and source checks. |
| Future · Additional PPC Modules | Register each authorized module with its own lifecycle, data requirements, source evidence and acceptance tests. |

Pause at each phase boundary for explicit approval before opening the next phase.
