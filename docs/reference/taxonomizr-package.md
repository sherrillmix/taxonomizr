# taxonomizr: Functions to Work with NCBI Accessions and Taxonomy

Functions for assigning taxonomy to NCBI accession numbers and taxon IDs
based on NCBI's accession2taxid and taxdump files. This package allows
the user to download NCBI data dumps and create a local database for
fast and local taxonomic assignment.

## Details

taxonomizr provides some simple functions to parse NCBI taxonomy files
and accession dumps and efficiently use them to assign taxonomy to
accession numbers or taxonomic IDs
(<https://www.ncbi.nlm.nih.gov/Taxonomy/taxonomyhome.html/>). This is
useful for example to assign taxonomy to BLAST results. This is all done
locally after downloading the appropriate files from NCBI using included
functions. The major functions are:

- [`prepareDatabase`](https://github.com/sherrillmix/taxonomizr/reference/prepareDatabase.md):
  download data from NCBI and prepare SQLite database

- `link{accessionToTaxa}`: convert accession numbers to taxonomic IDs

- [`getTaxonomy`](https://github.com/sherrillmix/taxonomizr/reference/getTaxonomy.md):
  convert taxonomic IDs to taxonomy

More specialized functions are:

- [`getId`](https://github.com/sherrillmix/taxonomizr/reference/getId.md):
  convert a biological name to taxonomic ID

- [`getAccessions`](https://github.com/sherrillmix/taxonomizr/reference/getAccessions.md):
  find accessions for a given taxonomic ID

## See also

[`prepareDatabase`](https://github.com/sherrillmix/taxonomizr/reference/prepareDatabase.md),
[`accessionToTaxa`](https://github.com/sherrillmix/taxonomizr/reference/accessionToTaxa.md),
[`getTaxonomy`](https://github.com/sherrillmix/taxonomizr/reference/getTaxonomy.md)

## Author

**Maintainer**: Scott Sherrill-Mix <ssm@msu.edu>

Authors:

- Scott Sherrill-Mix <ssm@msu.edu>

## Examples

``` r
if (FALSE) { # \dontrun{
  if(readline(
    "This will download a lot data and take a while to process.
     Make sure you have space and bandwidth. Type y to continue: "
  )!='y')
    stop('This is a stop to make sure no one downloads a bunch of data unintentionally')

  prepareDatabase('accessionTaxa.sql')
  blastAccessions<-c("Z17430.1","Z17429.1","X62402.1")
  ids<-accessionToTaxa(blastAccessions,'accessionTaxa.sql')
  getTaxonomy(ids,'accessionTaxa.sql')
} # }
```
