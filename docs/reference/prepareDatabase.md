# Download data from NCBI and set up SQLite database

Convenience function to do all necessary preparations downloading names,
nodes and accession2taxid data from NCBI and preprocessing into a SQLite
database for downstream use.

## Usage

``` r
prepareDatabase(
  sqlFile = "nameNode.sqlite",
  tmpDir = ".",
  getAccessions = TRUE,
  vocal = TRUE,
  ...
)
```

## Arguments

- sqlFile:

  character string giving the file location to store the SQLite database

- tmpDir:

  location for storing the downloaded files from NCBI. (Note that it may
  be useful to store these somewhere convenient to avoid redownloading)

- getAccessions:

  if TRUE download the very large accesssion2taxid files necessary to
  convert accessions to taxonomic IDs

- vocal:

  if TRUE output messages describing progress

- ...:

  Arguments passed on to
  [`getNamesAndNodes`](https://github.com/sherrillmix/taxonomizr/reference/getNamesAndNodes.md),
  [`getAccession2taxid`](https://github.com/sherrillmix/taxonomizr/reference/getAccession2taxid.md),
  [`read.accession2taxid`](https://github.com/sherrillmix/taxonomizr/reference/read.accession2taxid.md)

  `url`

  :   the url where taxdump.tar.gz is located

  `fileNames`

  :   the filenames desired from the tar.gz file

  `protocol`

  :   the protocol to be used for downloading. Probably either `'http'`
      or `'ftp'`. Overridden if `url` is provided directly

  `resume`

  :   if TRUE attempt to resume downloading an interrupted file without
      starting over from the beginning

  `baseUrl`

  :   the url of the directory where accession2taxid.gz files are
      located

  `types`

  :   the types if accession2taxid.gz files desired where type is the
      prefix of xxx.accession2taxid.gz. The default is to download all
      nucl\_ accessions. For protein accessions, try `types=c('prot')`.

  `extraSqlCommand`

  :   for advanced use. A string giving a command to be called on the
      SQLite database before loading data. A couple potential uses:

      - "pragma temp_store = 2;" to keep all SQLite temp files in
        memory. Don't do this unless you have a lot (\>100 Gb) of RAM

  `indexTaxa`

  :   if TRUE add an index for taxa ID. This would only be necessary if
      you want to look up accessions by taxa ID e.g.
      [`getAccessions`](https://github.com/sherrillmix/taxonomizr/reference/getAccessions.md)

  `overwrite`

  :   If TRUE, delete accessionTaxa table in database if present and
      regenerate

## Value

a vector of character string giving the path to the SQLite file

## See also

[`getNamesAndNodes`](https://github.com/sherrillmix/taxonomizr/reference/getNamesAndNodes.md),
[`getAccession2taxid`](https://github.com/sherrillmix/taxonomizr/reference/getAccession2taxid.md),
[`read.accession2taxid`](https://github.com/sherrillmix/taxonomizr/reference/read.accession2taxid.md),
[`read.nodes.sql`](https://github.com/sherrillmix/taxonomizr/reference/read.nodes.sql.md),
[`read.names.sql`](https://github.com/sherrillmix/taxonomizr/reference/read.names.sql.md)

## Examples

``` r
if (FALSE) { # \dontrun{
  if(readline(
    "This will download a lot data and take a while to process.
     Make sure you have space and bandwidth. Type y to continue: "
  )!='y')
    stop('This is a stop to make sure no one downloads a bunch of data unintentionally')

  prepareDatabase()
} # }
```
