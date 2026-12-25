# vautils

Helper functions for everyday data processing in R: reading tables from many file formats with one function, working with `data.table` objects, text, plots, and short operators for common operations.

This is a personal collection under active development, so functions may still change.

## Installation

```r
# install.packages("remotes")
remotes::install_github("aushev/vautils")
```

Some functions need additional packages, for example `openxlsx` for Excel files, `arrow` for Parquet files, and `googledrive` for files on Google Drive. They are listed under `Suggests` in [DESCRIPTION](DESCRIPTION).

## Reading files

`flexread()` chooses how to read a file by its extension and returns a `data.table`:

```r
library(vautils)

flexread("scores.csv")                       # text files: with data.table::fread()
flexread("data.xlsx", sheetName = "visits")  # Excel, sheet by name or by index
flexread("data.xlsx::visits")                # the same, shorter
flexread("scores.parquet")                   # Parquet file, or a directory with them

# read only what is needed, and set the key
flexread("scores.csv", select = c("id", "score"), filter = "score > 5", keyby = "id")

# try several locations, use the first one that works
flexread(c("D:/data/scores.csv", "scores.csv"))
```

It also reads zip, RData, SAS (`sas7bdat`) and SPSS (`sav`) files.

## Working with tables

```r
dt1 <- data.table(id = 1:4, group = c("a", "a", "b", NA), const = "x")

tab(dt1$group)           # counts and percentages, including NA
#    dt1$group Count  FreqP
# 1:         a     2 50.00%
# 2:         b     1 25.00%
# 3:      <NA>     1 25.00%

dt_deluselesscols(dt1)   # drop columns with only one value: here, const (changes dt1 itself)

dt2 <- data.table(id = 1:2, age = c(30, 41))
mergeR(dt1, dt2, by = "id")   # add columns from another table, keep all rows of dt1
```

## Short operators

| Operator | Meaning | Example | Result |
|---|---|---|---|
| `%+%` | paste text | `"a" %+% "b"` | `"ab"` |
| `%&%` | intersection | `1:3 %&% 2:5` | `2 3` |
| `%-%` | difference | `1:3 %-% 2` | `1 3` |
| `%!in%` | not in | `5 %!in% 1:3` | `TRUE` |
| `%~~%` | matches a pattern | `"apple" %~~% "pp"` | `TRUE` |
| `%bw%` | between, excluding the limits | `5 %bw% c(1, 5)` | `FALSE` |
| `%bbww%` | between, including the limits | `5 %bbww% c(1, 5)` | `TRUE` |

## Other helpers

- `cs("id name age")` splits a string into a vector: `"id" "name" "age"`.
- `savev()` and `loadv()` save and load RData files, and report the file size and the objects loaded.
- `ggsaveopen()` saves a plot and opens the file.
- RStudio addins, for example to view the selected object or read a table from the clipboard with `flexread()`.

## Good to know

- `library(vautils)` also attaches `data.table`.
- `load()` is replaced by `loadv()`. Use `base::load()` for the original.
- `ggplot2` has its own `%+%`. Load `ggplot2` before `vautils` to paste text with it.

## License

[MIT](LICENSE.md)
