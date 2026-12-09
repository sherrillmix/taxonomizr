# Switch from data.table to SQLite

In version 0.5.0, taxonomizr switched from data.table to SQLite name and
node lookups. See below for more details.

## Details

Version 0.5.0 marked a change for name and node lookups from using
data.table to using SQLite. This was necessary to increase performance
(10-100x speedup for
[`getTaxonomy`](https://github.com/sherrillmix/taxonomizr/reference/getTaxonomy.md))
and create a simpler interface (a single SQLite database contains all
necessary data). Unfortunately, this switch requires a couple breaking
changes:

- [`getTaxonomy`](https://github.com/sherrillmix/taxonomizr/reference/getTaxonomy.md)
  changes from `getTaxonomy(ids,namesDT,nodesDT)` to
  `getTaxonomy(ids,sqlFile)`

- [`getId`](https://github.com/sherrillmix/taxonomizr/reference/getId.md)
  changes from `getId(taxa,namesDT)` to `getId(taxa,sqlFile)`

- [`read.names`](https://github.com/sherrillmix/taxonomizr/reference/read.names.md)
  is deprecated, instead use
  [`read.names.sql`](https://github.com/sherrillmix/taxonomizr/reference/read.names.sql.md).
  For example, instead of calling `names<-read.names('names.dmp')` in
  every session, simply call
  `read.names.sql('names.dmp','accessionTaxa.sql')` once (or use the
  convenient
  [`prepareDatabase`](https://github.com/sherrillmix/taxonomizr/reference/prepareDatabase.md))).

- [`read.nodes`](https://github.com/sherrillmix/taxonomizr/reference/read.nodes.md)
  is deprecated, instead use
  [`read.names.sql`](https://github.com/sherrillmix/taxonomizr/reference/read.names.sql.md).
  For example. instead of calling `nodes<-read.names('nodes.dmp')` in
  every session, simply call
  `read.nodes.sql('nodes.dmp','accessionTaxa.sql')` once (or use the
  convenient
  [`prepareDatabase`](https://github.com/sherrillmix/taxonomizr/reference/prepareDatabase.md)).

I've tried to ease any problems with this by overloading
[`getTaxonomy`](https://github.com/sherrillmix/taxonomizr/reference/getTaxonomy.md)
and
[`getId`](https://github.com/sherrillmix/taxonomizr/reference/getId.md)
to still function (with a warning) if passed a data.table names and
nodes argument and providing a simpler
[`prepareDatabase`](https://github.com/sherrillmix/taxonomizr/reference/prepareDatabase.md)
function for completing all setup steps (hopefully avoiding direct calls
to
[`read.names`](https://github.com/sherrillmix/taxonomizr/reference/read.names.md)
and
[`read.nodes`](https://github.com/sherrillmix/taxonomizr/reference/read.nodes.md)
for most users).

I plan to eventually remove data.table functionality to avoid a split
codebase so please switch to the new SQLite format in all new code.

## See also

[`getTaxonomy`](https://github.com/sherrillmix/taxonomizr/reference/getTaxonomy.md),
[`read.names.sql`](https://github.com/sherrillmix/taxonomizr/reference/read.names.sql.md),
[`read.nodes.sql`](https://github.com/sherrillmix/taxonomizr/reference/read.nodes.sql.md),
[`prepareDatabase`](https://github.com/sherrillmix/taxonomizr/reference/prepareDatabase.md),
[`getId`](https://github.com/sherrillmix/taxonomizr/reference/getId.md)
