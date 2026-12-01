# dsDates 0.0.6

Server date operations for DataSHIELD. Plain `data.frame` columns with class
exactly `"Date"`, including dsOMOP date outputs, work directly. Coarse month/year
labels from dsOMOP are not Dates; use their plain-Date sibling columns.

## Install and configure

From the source checkout, run `R CMD INSTALL dsDates`. The server package needs
only base R. Install dsDatesClient 0.0.2 on the analyst machine (it needs DSI).
Upgrade both packages together: the old serialized-format protocol is rejected.

Refresh the DataSHIELD profile from DESCRIPTION. Register **only assign methods**:
`asDateDS`, `makeDateDS`, `dateDiffDS`, `subsetByDateDS`, `addDateColumnDS`.
Remove any old dsDates `cbind` registration. No aggregate methods are supplied.
These functions return objects to the server's assignment engine, never to the
analyst. Do not register them as aggregate methods.

The server reads `nfilter.subset`, `nfilter.string`, and
`datashield.privacyControlLevel`, falling back to their `default.` options and
then to 3, 80 and `"permissive"`, respectively. Invalid configured numeric limits
fail closed. Subsetting and column addition require `"permissive"` mode.
Subsetting checks the selected rows and any non-empty complement against
`nfilter.subset`; empty selections are blocked. Both the legacy numeric-mask
mode and the data-frame mode receive these checks. Row counts are not reported.
Custodians should set these options in their DataSHIELD profile.

## Analyst usage

With logged-in DSI connections in `conns` and a server data frame `visits`:

```r
# Existing dsOMOP Date columns need no conversion.
dsDatesClient::ds.dateDiff("visits$start_date", "visits$end_date",
                          newobj = "duration_days", datasources = conns)
dsDatesClient::ds.subsetByDate("visits", "start_date", year = 2020,
                              newobj = "visits2020", datasources = conns)
dsDatesClient::ds.asDate("visits$date_text", format = "%d/%m/%Y",
                        newobj = "parsed_date", datasources = conns)
dsDatesClient::ds.makeDate("person$year_of_birth", "person$month_of_birth",
                          "person$day_of_birth", newobj = "birth_date",
                          add_as_column = TRUE, datasources = conns)
```

All results remain on the servers. Use separately approved DataSHIELD aggregate
methods to analyse them; those methods must apply their own disclosure filters.

## Input and compatibility notes

Object references are simple ASCII names starting with a letter, optionally
followed by `$column`; subsequent characters can include letters, digits,
underscores and dots. Arbitrary R expressions and nested indexing are rejected.
Resolution is limited to objects in the current server session.

Formats are hex of printable UTF-8 string bytes, at most 128 decoded bytes and
within `nfilter.string`. The server validates the hex, UTF-8 and supported
strptime directives before conversion. It never deserializes analyst input.
See `?asDateDS` for the directive list. Parsing follows the server's locale.

Invalid or missing dates yield NA without record values, counts or parsing
warnings. Missing month/day components default to 1; missing time components
default to 0; a missing year stays missing. POSIXct construction uses UTC.
Differences in months/years use 30.44/365.25 days, not calendar arithmetic.
Vectors must have matching lengths. Adding a column replaces an existing column
of that exact name without recycling or temporary assignments.

`subsetByDateDS()` keeps its numeric 0/1 mask default for direct server callers;
`return.data.frame = TRUE` produces the subset for the client. Missing dates are
excluded. Ranges are inclusive and cannot be combined with component selectors.
The old exported `cbind` was removed in favour of `addDateColumnDS`.

## Micro-tests

```r
testthat::test_local("dsDates")
```

Tests cover each assign method, plain Date columns, format validation, unsafe
references and disclosure settings. The companion client's one-site DSLite test
uses the strict parser and inspects its local test server without exposing raw
records through an aggregate method.
