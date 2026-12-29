# Production Planning System

**Production Planning & Control**

Data-driven production planning, forecasting and operational decision-making.

Group 5's workspace includes shared data tools and five modules: Forecasting, Aggregate Planning, Facility Layout, Facility Location and Inventory Planning.

## Run in RStudio

Open `production_planning_group_5.Rproj` in RStudio. Run the installer once in the R console, then open `app.R` and select **Run App**.

```r
source("install_packages.R")
shiny::runApp(".")
```

Run commands from the directory containing `app.R`. The application was tested with R 4.6.0 and R 4.6.2. The deployment manifest targets R 4.6.0.

## Use the workspace

1. On the dashboard or in **Data**, upload a UTF-8 CSV or XLSX workbook, or choose a synthetic sample. Use distinct, nonblank headers. For Excel, select a worksheet and click **Load Worksheet**. The **Data** page previews rows and missing values.
2. Expand **Forecasting** in the sidebar and open a method under its course group. Import a file or the current dataset, edit the table, or choose a sample. Import detects standard headers such as **Month** and **Demand**. Use **Change Input Columns** when needed. Choose a single method or use **Compare methods** within the workspace, set parameters, and select **Run Forecast**. Forecasts can be sent to Aggregate Planning from the results.
3. Expand **Aggregate Planning** and open a method in its course group. Import a planning file, edit the periods, select a sample, or use **Import a forecast from Forecasting**. Review working days, productivity, plant options and costs. Run the chosen method or use **Compare methods** in the same workspace. Review solver details, transportation comparison, or original and rounded plans as applicable.
4. In **Facility Layout**, select a method in the sidebar and load a course or labeled synthetic example, or edit the CSV tables. ROC can also import a workbook. Geometric CRAFT accepts redrawn footprints for unequal-area exchanges. CORELAP accepts the placing ratings supplied for alternative positions.
5. In **Facility Location**, select an evaluation or optimization method. Factor Rating updates as the input changes. Allocation can fulfill all demand or use customer demands as sales caps. Weiszfeld displays the path and the calculations for each iteration.
6. **Inventory Planning** includes ABC, EOQ and reorder point, EPQ, all-units discounts, and discrete and normal Newsvendor. Each uploader offers a CSV template. Select **Calculate Policy** to view the recommendation and calculations. Hover or tap charts to inspect values and download the selected table as CSV.

Inventory rates share an annual basis of 12 months, 52 weeks and the configured number of working days. The normal and discrete Newsvendor demand inputs refer to one selling period. Enter discrete probabilities as decimals that sum to 1. The `data/examples/` folder holds the shared sample and `data/templates/` contains the seven downloadable inventory input tables.

### Method suggestions after data entry

Dashboard and Data show a suggestion when standard demand columns are present. Forecasting and Aggregate Planning update their suggestions when you load, import, or edit their input rows. **Use Suggested Method** and **Use Suggested Strategy** select the suggested calculation in the workspace. Review the method settings before running it.

- Forecasting shows a next-period preview based on standard parameters and up to the latest 120 observations. For at least eight observations, it ranks evaluable methods by one-step chronological MAD. For shorter usable series, it shows a moving-average preview. Monthly calendar data can qualify for 12-period seasonal methods when the training windows contain enough observations.
- Aggregate Planning suggests Level for constant demand per working day and Chase for varying demand per working day. Review productivity, costs and capacity and run **Compare methods** to rank feasible workforce plans.

## Extend the application

`app.R` contains the module registry. Each entry declares its navigation, data requirements and namespaced UI and server. Shiny loads files from `R/` automatically. Module UIs return a list of `bslib::nav_panel()` objects.

The shared data reactive returns `list(dataset, revision)` for the current session. The raw typed rows are in `dataset$rows`. Replacing or clearing the current dataset advances the revision. Each module owns its editable data and file-column choices.

See [requirements](REQUIREMENTS.md), [roadmap](ROADMAP.md) and [project status](PROJECT_STATUS.md) for academic coverage and review notes.

## Test locally

```sh
Rscript tests/test_phase0.R
Rscript tests/test_forecasting.R
Rscript tests/test_aggregate.R
Rscript tests/test_facility_layout.R
Rscript tests/test_facility_location.R
Rscript tests/test_inventory_planning.R
```

## Prepare the deployment manifest

Run this from the project root when deployable files or application packages change. The explicit file list includes the application code, web assets, shared sample and approved templates.

The supplied manifest records the application's installed dependencies. Regenerating it requires those packages in the active R library.

```r
source("install_packages.R")
source("R/inventory_planning.R", encoding = "UTF-8")
rsconnect::writeManifest(
  appDir = ".",
  appFiles = c(
    "app.R", list.files("R", full.names = TRUE),
    list.files("www", recursive = TRUE, full.names = TRUE),
    "data/examples/monthly_demand.csv",
    file.path("data", "templates", unname(inventory_templates()))
  )
)
```

## Submit and publish manually

1. Extract `production_planning_group_5.zip`. Upload the contents of `production_planning_group_5` to the Group 5 repository root. Keep `app.R`, `manifest.json`, `R/`, `www/` and `data/` at the levels shown in the archive. Include the README, installer, RStudio project, test scripts, project documentation and `.gitignore`. Course materials and local uploads stay in the private workspace.
2. If the app already exists in Posit Connect Cloud, update the connected branch and republish the existing content to reuse its share URL. For a first publication, choose **Publish → Shiny**, select the repository and branch containing these files and set **Primary file** to `app.R`. The supplied manifest targets R 4.6.0. [Posit Shiny deployment](https://docs.posit.co/connect-cloud/how-to/r/shiny-r.html#deploy-from-github) · [Supported R versions](https://docs.posit.co/connect-cloud/user/platform/r.html)
3. Open the published app and use its public share link. Check it in a signed-out browser or on a phone. Submit the GitHub repository link and the published app link through the course workflow. [Posit content sharing](https://docs.posit.co/connect-cloud/user/share/)
