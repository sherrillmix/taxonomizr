# Find a given taxa by name

Find a taxa by string in the NCBI taxonomy. Note that NCBI species are
stored as Genus species e.g. "Bos taurus". Ambiguous taxa names will
return a comma concatenated string e.g. "123,234" and generate a
warning.

## Usage

``` r
getId(taxa, sqlFile = "nameNode.sqlite", onlyScientific = TRUE)
```

## Arguments

- taxa:

  a vector of taxonomic names

- sqlFile:

  a string giving the path to a SQLite file containing a names tables

- onlyScientific:

  If TRUE then only match to scientific names. If FALSE use all names in
  database for matching (potentially increasing ambiguous matches).

## Value

a vector of character strings giving taxa IDs (potentially comma
concatenated for any taxa with ambiguous names)

## See also

[`getTaxonomy`](https://github.com/sherrillmix/taxonomizr/reference/getTaxonomy.md),
[`read.names.sql`](https://github.com/sherrillmix/taxonomizr/reference/read.names.sql.md),
[`getCommon`](https://github.com/sherrillmix/taxonomizr/reference/getCommon.md)

## Examples

``` r
namesText<-c(
  "1\t|\tall\t|\t\t|\tsynonym\t|",
  "1\t|\troot\t|\t\t|\tscientific name\t|",
  "3\t|\tMulti\t|\tBacteria <prokaryotes>\t|\tscientific name\t|",
  "4\t|\tMulti\t|\tBacteria <prokaryotes>\t|\tscientific name\t|",
  "2\t|\tBacteria\t|\tBacteria <prokaryotes>\t|\tscientific name\t|",
  "2\t|\tMonera\t|\tMonera <Bacteria>\t|\tin-part\t|",
  "2\t|\tProcaryotae\t|\tProcaryotae <Bacteria>\t|\tin-part\t|"
)
tmpFile<-tempfile()
writeLines(namesText,tmpFile)
sqlFile<-tempfile()
read.names.sql(tmpFile,sqlFile)
getId('Bacteria',sqlFile)
#> [1] "2"
getId('Not a real name',sqlFile)
#> [1] NA
getId('Multi',sqlFile)
#> Warning: Multiple taxa ids found for Multi. Collapsing with commas
#> [1] "3,4"
```
