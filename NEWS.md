# dsDates 0.0.6

- Replace analyst-controlled R deserialization with bounded, validated hex of
  UTF-8 format text. Reject the old serialized protocol and unsupported formats.
- Resolve only simple session object/column references, without parsing or
  evaluating analyst-supplied code.
- Replace the exported `cbind` helper with `addDateColumnDS`; fix day/month/year
  matching on plain data.frame Date columns, including dsOMOP output.
- Add `dateDiffDS` and a data-frame output mode for `subsetByDateDS`, removing
  the client's need for dsBase. Keep all methods assign-only.
- Apply server nfilter.subset checks to selections and non-empty complements;
  block empty subsets and respect configured privacy mode and string limits.
- Support existing Date vectors, empty/all-missing conversions, exact column
  replacement, equal-length components and UTC POSIXct construction. Invalid
  dates become NA without record-derived warnings or values in errors.
- Use base R throughout; remove wkb and lubridate dependencies.
- Treat invalid source encodings and parser-failing text rows as NA without
  discarding valid rows; suppress diagnostics from unrepresentable Date
  components, following an independent privacy review.
- Replace placeholder documentation and metadata, add usage and migration notes,
  and consolidate tests into a small testthat suite. Identify authors from git
  history and retain the existing MIT licence.
