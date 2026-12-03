# dsDates

`dsDates` supplies server-side date operations for
[DataSHIELD](https://www.datashield.org/): conversion, construction, absolute
differences and date-based subsets. Analysts call these operations through
[dsDatesClient](https://github.com/isglobal-brge/dsDatesClient); results stay in
the server session. Plain `Date` columns, including those produced by dsOMOP,
work directly.

## Choose the right package

| Role | Install | Compatible release |
| --- | --- | --- |
| Analyst | dsDatesClient on your computer | **0.0.2** |
| DataSHIELD administrator | dsDates in the server's R environment | **0.0.6** |

These packages have different version numbers. Upgrade them together: the old
serialized-format protocol is incompatible. The server uses base R; the client
needs DSI and R's standard methods package.

## Analysts

Install the released client from GitHub:

```r
install.packages("remotes")
remotes::install_github("isglobal-brge/dsDatesClient", ref = "0.0.2")
```

Use the DSI driver and login procedure supplied by your DataSHIELD administrator.
For Opal, install `DSOpal`; the [DataSHIELD connection guide](https://opaldoc.obiba.org/en/latest/r-user-guide/datashield.html)
explains how to create a session.

## DataSHIELD administrators

In **Opal → Administration → DataSHIELD → Packages → Add Package**, choose
GitHub, organization `isglobal-brge`, package `dsDates`, reference `0.0.6`.
Enable **Allow R packages management** in Opal's general configuration if needed.
Then **Publish** the package's methods into the selected profile. From R:

```r
install.packages("opalr")
# Set these environment variables locally to your Opal URL and admin token.
o <- opalr::opal.login(url = Sys.getenv("OPAL_URL"),
                       token = Sys.getenv("OPAL_ADMIN_TOKEN"))
profile <- "default"  # Replace with the profile used by your analysts.
opalr::dsadmin.install_github_package(
  o, pkg = "dsDates", username = "isglobal-brge", ref = "0.0.6",
  profile = profile
)
opalr::dsadmin.publish_package(o, pkg = "dsDates", profile = profile)
opalr::opal.logout(o)
```

See the [Opal administration guide](https://opaldoc.obiba.org/en/latest/web-user-guide/administration/datashield.html).
Publish **only assign methods**: `asDateDS`, `makeDateDS`, `dateDiffDS`,
`subsetByDateDS` and `addDateColumnDS`, as declared in [DESCRIPTION](DESCRIPTION).
Remove any old dsDates `cbind` registration. No aggregate methods are supplied;
these functions must never be published as aggregate methods.

On **Opal/Rock**, install the package on every R server in the profile's cluster;
see the [Rock documentation](https://rockdoc.obiba.org/en/latest/).
On **Armadillo**, include tag `0.0.6` in the R image used by your
[DataSHIELD profile](https://molgenis.github.io/molgenis-service-armadillo/pages/install_management/armadillo_management/#configure-datashield-profiles)
and configure the same assign-only method list and privacy options there.
Publishing dsDates does not supply an `Options` block: administrators must set
or retain the shared privacy options described below.

## Analyst quick start

Assume `conns` contains logged-in DSI connections and `visits` is a server data
frame whose `start_date` and `end_date` columns are plain Dates.

```r
# Add an absolute duration in days to the server data frame.
dsDatesClient::ds.dateDiff(
  "visits$start_date", "visits$end_date",
  newobj = "duration_days", datasources = conns
)
# Create a server subset; disclosure thresholds apply.
dsDatesClient::ds.subsetByDate(
  "visits", "start_date", range = c("2020-01-01", "2020-12-31"),
  newobj = "visits2020", datasources = conns
)
```

Use `dsDatesClient::ds.asDate()` to parse text and `dsDatesClient::ds.makeDate()`
to construct dates from components. See [date operations and compatibility](inst/doc/date-operations.md)
for all four examples and the [OMOP dates tutorial](https://isglobal-brge.github.io/dsOMOPClient/articles/book-09-dates.html)
for context on OMOP date representations.

## Privacy and compatibility

All results remain on the servers. Subsetting and column addition require
`datashield.privacyControlLevel = "permissive"`. The server reads
`nfilter.subset` and `nfilter.string`, falling back to their `default.` options
and then to 3 and 80; the privacy mode similarly defaults to `"permissive"`.
Subsetting checks the selection and any non-empty complement, blocks empty
selections and returns no row counts. Separately approved aggregate methods
must apply their own disclosure filters.

Missing or invalid dates become `NA`. Month/year differences are approximate
durations (30.44/365.25 days), and coarse dsOMOP month/year labels are not Dates.
See the [detailed input and privacy notes](inst/doc/date-operations.md),
[NEWS](NEWS.md) and [GitHub releases](https://github.com/isglobal-brge/dsDates/releases).

## Licence, citation and support

Licensed under [MIT](LICENSE.md). Use `citation("dsDates")` for the installed
version and cite `dsDatesClient` when using the client. Report problems and
feature requests in [GitHub issues](https://github.com/isglobal-brge/dsDates/issues),
with versions and a synthetic example without credentials or patient records.
