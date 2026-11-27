# STA304: Study Breaks and Perceived Learning

## Public website

Not deployed yet. Deployment files are prepared; the project owner will publish the app and add the public URL here.

## Run locally

Open this folder in RStudio. Install the existing app dependencies if needed:

```r
install.packages(c("shiny", "DT"))
```

Open `app.R` and click **Run App**, or run:

```r
shiny::runApp(".")
```

## App files

| File | Purpose |
| --- | --- |
| [app.R](app.R) | D: application layout, retained exploration views and module integration |
| [data_filter.R](data_filter.R) | A: shared data loading, filter and response table |
| [survey_public.csv](survey_public.csv) | A: cleaned public survey data |
| [R/member_b.R](R/member_b.R) | B: interactive RQ1 and RQ2 plots, statistics and interpretations |
| [manifest.json](manifest.json) | D: R version, package dependencies and deployment file list |

The original exploration plots, variable choices, colours and 80-89% grade comparison are retained under **Explore data**. **Selected respondents** shows the current shared selection; choosing All responses in the sidebar restores the full sample. The 80-89% comparison shows only respondents in that grade group within the current selection. Selecting another grade therefore leaves that comparison empty, with a message.

The sidebar filter supplies the same selected responses to the exploration views, both research-question pages and the response table. Each analysis then applies its existing complete-response rules. Exploration descriptions update with the selected variables and responses, using the original simple linear regression. Plot colours and B's axis limits change the display; axis limits do not change the fitted model.

## Integration status

A and B are connected through `memberBUI("b")` and `memberBServer("b", filtered_data)`. C's RQ3 and About content have not been supplied and are not included yet. C should use the same `filtered_data` returned by `data_filter_server()`.

The existing prior statistics grade filter describes academic background. TA acceptance of this filter for the demographic-filter requirement has not been confirmed.

## Checks

Run the existing B checks from the app folder:

```r
source("check_B.R")
```

In the running app, check both exploration views and both research-question pages, variable choices, colours, fitted-line switches, axis limits, grade filters, reset, and table search and sorting. Confirm that an empty subgroup displays a message and that zooming leaves the model statistics unchanged.

The existing `check_B.R` passed in R 4.4.2. D's integration checks passed for shared filtering, both research-question outputs, small and empty subgroups with the default variables, and unchanged regression statistics when adjusting axis limits. Browser checks confirmed page switching, linked filtering, reset, and data-table search and sorting. The full-sample counts are 48 for RQ1 and 45 for RQ2.

After restoring the exploration views, all six variable combinations matched the original app's derived values and plotted responses. Checks passed for 84 exploration views across the seven grade-filter choices, including empty comparisons and updated descriptions. B's existing checks, linked filtering and unchanged statistics after zooming passed again. Browser checks confirmed the restored plots, the empty 80-89% comparison under another grade selection, both research-question pages and reset.

The fetched B files at `origin/main` commit `613d718` still raise an error when an empty subgroup is used with the break-time proportion variable. The empty-subgroup fix described in B's handoff is not present in that revision. The B module and its checks have been left unchanged.

Repeat the integration checks after A supplies the final demographic filter and after C's module is connected.

## Deployment

The current A/B integration is prepared for deployment. It is not the final A/B/C integration. The project owner will publish it.

Upload the updated `app.R`, `README.md` and generated `manifest.json` to the GitHub repository. Keep these existing application files at the same paths:

- `data_filter.R`
- `R/member_b.R`
- `survey_public.csv`

The manifest includes only `app.R`, `data_filter.R`, `R/member_b.R` and `survey_public.csv` as application files. It does not bundle the raw response dataset, group form, reports or analysis scripts. Package versions are recorded automatically from the tested R environment; no analysis method is added.

In Posit Connect Cloud, select **Publish**, **Shiny**, repository **ffac-ut/sta304**, branch **main**, and primary file **app.R**. Publish when ready. These steps follow the [official Posit deployment guide](https://docs.posit.co/connect-cloud/how-to/r/shiny-r.html).

After publishing, replace the status under Public website with the public app URL. Check every control on the deployed app and confirm that the URL opens in a private browser window without signing in.

If A, B or C changes an application file, regenerate the manifest before publishing the update. From this folder, install `rsconnect` if needed and run:

```r
install.packages("rsconnect")
rsconnect::writeManifest(
  appFiles = c("app.R", "data_filter.R", "R/member_b.R", "survey_public.csv"),
  appPrimaryDoc = "app.R",
  appMode = "shiny"
)
```

After C is integrated, add C's file names and any data files it requires to `appFiles` before regenerating the manifest. See the [official manifest documentation](https://rstudio.github.io/rsconnect/reference/writeManifest.html).
