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
| [app.R](app.R) | D: one analysis page, sample comparison and module integration |
| [data_filter.R](data_filter.R) | A: shared data loading, filter and response table |
| [survey_public.csv](survey_public.csv) | A: cleaned public survey data |
| [R/member_b.R](R/member_b.R) | B: interactive RQ1 and RQ2 plots, statistics and interpretations |
| [manifest.json](manifest.json) | D: R version, package dependencies and deployment file list |

**Explore data** is the single analysis page. It contains three explanatory-variable choices, two response-variable choices, point colours, a fitted-line switch, axis limits, model statistics and interpretations. Selecting break frequency and efficiency agreement labels the view RQ1; selecting break duration and next-day retention labels it RQ2. Other variable combinations are labelled exploratory comparisons.

The **Respondents shown** selector retains the original comparison between the selected respondents and the 80-89% grade group. **Selected respondents** uses A's shared sidebar filter; choosing All responses restores the full sample. The 80-89% comparison uses only that grade group within the sidebar selection. Selecting another grade therefore leaves this comparison empty, with a message.

The plot and the response table use A's shared selection. Both comparison views use B's existing complete-response and minimum-sample rules, simple linear regression, statistics and interpretations. Colours, the fitted-line switch and axis limits change the display without changing the fitted model.

## Integration status

The agreed analysis scope covers numerical variables: break frequency, break duration and break-time proportion in relation to self-rated retention and efficiency agreement. Collected break activities, including exercise/gaming categories and `activity_profile`, are outside the research scope. Activity-group comparisons and their ANOVA are not planned for the app.

A's `data_filter_server()` supplies the shared `filtered_data`. D calls B's existing `bPlotUI()` and `bPlotServer()` once to provide the combined analysis page. The A and B source files are unchanged. C's remaining interpretations and About content have not been supplied and are not included yet. No replacement RQ3 is assumed. Any analysis content supplied by C should follow the agreed numerical-variable scope and use the same shared selection.

The existing prior statistics grade filter describes academic background. TA acceptance of this filter for the demographic-filter requirement has not been confirmed.

## Checks

Run the existing B checks from the app folder:

```r
source("check_B.R")
```

In the running app, check all variable choices on Explore data, the RQ1/RQ2 labels, both respondent comparisons, colours, the fitted-line switch, axis limits, grade filters, reset, and table search and sorting. Confirm that an empty comparison displays a message and that zooming leaves the model statistics unchanged.

The existing `check_B.R` passed in R 4.4.2. After combining the duplicate pages, D's integration checks passed for all 84 combinations of six variable pairs, seven grade filters and two respondent comparisons. Plotted responses and fitted coefficients matched B's existing helpers. RQ1 uses 48 full-sample responses and RQ2 uses 45. Colour, fitted-line and zoom controls left the model statistics unchanged.

Browser checks confirmed a single analysis page, switching between the RQ1/RQ2 combinations, the retained 80-89% comparison and a clear empty-comparison message when the sidebar selects another grade and the explanatory variable is break-time proportion.

D validates that a comparison contains responses before passing it to B's plotting code. Empty comparisons display a message for all three explanatory-variable choices, including break-time proportion. The standalone B module and its checks remain unchanged.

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
