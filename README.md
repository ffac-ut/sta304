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
| [app.R](app.R) | Integrated app based on `f746877`, with reactive RQ summaries and two exploratory plots |
| [data_filter.R](data_filter.R) | A: shared data loading, filter and response table |
| [survey_public.csv](survey_public.csv) | A: cleaned public survey data |
| [R/member_b.R](R/member_b.R) | B: interactive RQ1 and RQ2 plots, statistics and interpretations |
| [manifest.json](manifest.json) | D: R version, package dependencies and deployment file list |

**Research questions** contains the RQ1/RQ2 interpretations and regression summaries. **Explore data** contains two interactive plots, one for efficiency agreement and one for next-day retention, with three explanatory-variable choices, point colours and adjustable axis limits.

The grade filter in Explore data supplies the selected respondents to both plots, the response table and the RQ summaries. Choose All responses for the full sample or 80-89% to view that grade group.

The existing simple linear regression, sample rules and plot controls are retained. RQ1 keeps the frequency/efficiency pair and RQ2 keeps the duration/retention pair when the exploratory horizontal axis changes. Colours and axis limits change the display without changing any fitted model. The original full-sample wording is retained for All responses; subgroup descriptions update with the filter.

## Integration status

The agreed analysis scope covers numerical variables: break frequency, break duration and break-time proportion in relation to self-rated retention and efficiency agreement. Collected break activities, including exercise/gaming categories and `activity_profile`, are outside the research scope. Activity-group comparisons and their ANOVA are not planned for the app.

A's `data_filter_server()` supplies the shared `filtered_data`. The current app uses the plotting and regression functions in `f746877`'s `app.R`; the standalone `R/member_b.R` is retained unchanged. C's final About content has not been supplied. No replacement RQ3 is assumed.

The project owner has confirmed that the prior statistics course grade filter satisfies the demographic-filter requirement for this project.

## Checks

Run the existing B checks from the app folder:

```r
source("check_B.R")
```

In the running app, check both exploratory plots, colours, axis limits, grade filters, reset, data-table search and sorting, and the RQ summaries under the same filter. Small or empty selections should display messages, and zooming should leave fitted models unchanged.

`check_B.R` checks the retained standalone B module. Separate R 4.4.2 integration checks cover the current app: 48 exploratory plot/filter/variable cases and 16 RQ/filter cases, including empty selections. Full-sample values and regression estimates match `f746877`: RQ1 n=48 and RQ2 n=45. Exploratory axis choices, colours and zoom leave the specified RQ models unchanged.

Browser checks cover the existing page layout, linked grade filtering, both plots, the data table, filtered RQ summaries, small-sample messages and reset.

The existing plot/model guards handle small and empty selections. The standalone B module, its checks, A's source and the survey data remain unchanged.

Repeat the relevant integration checks if the filter changes and after C's final About content is integrated.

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
