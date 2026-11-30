# Build a Cerebro data set from a Seurat object, by pointing and clicking.

Opens a local page that reads a trusted Seurat \`.rds\`, \`.qs2\` or
\`.qs\` file, works out what it contains, and lets you choose what the
resulting data set should show: which metadata columns are the grouping
variables, which dimensional reductions to carry, which assay and layer
the expression comes from. It then writes the \`.crb\` and, if asked,
packages it into a standalone Shiny app.

It does the same work as calling
[`exportFromSeurat`](https://www.mheming.com/CerebroNexus/reference/exportFromSeurat.md)
yourself. The difference is that it reads the object first and only
offers what is actually there – the layers that exist, the columns that
can serve as groups, the reductions that will survive the export – so
the choices that quietly go wrong in a hand-written call are visible
before anything is written.

## Usage

``` r
launchCerebroBuilder(
  host = "127.0.0.1",
  port = NULL,
  launch_browser = TRUE,
  max_file_size = Inf,
  examples_only = FALSE
)
```

## Arguments

- host:

  Address to bind; defaults to `127.0.0.1`, i.e. this machine only. Any
  other address (for example `0.0.0.0`) gives a warning, because other
  machines could then reach the Builder.

- port:

  Port to bind; defaults to a free one chosen by Shiny.

- launch_browser:

  Open a browser at the address with the access token; defaults to
  `TRUE`. The address is printed either way.

- max_file_size:

  Optional maximum size in MB for each local upload; defaults to `Inf`,
  so the local Builder does not impose an upload-size limit. The
  corresponding Shiny process option is restored when the Builder stops.
  Ignored when `examples_only = TRUE`.

- examples_only:

  Run the Builder as a demonstration that works with the bundled
  examples only; defaults to `FALSE`. See the section "Examples-only
  mode".

## Value

Does not return; runs until the app is stopped.

## What this is not

The object is read by a local background R worker, so run it on your own
machine or in your own RStudio Server session. It is not meant to be
deployed for other people to upload data to: it reads whatever path it
is given, and reading an \`.rds\` runs whatever code is inside it.

Each run gets a random access token. The page opens with it in its
address (`?token=...`), which is also printed in the R console; without
it the page is refused and no session starts, so neither a web page you
visit nor another user of a shared machine can drive the Builder.

## Examples-only mode

With `examples_only = TRUE` the Builder is a demonstration: visitors
load the bundled examples, configure and build them, and download the
result as a `.zip` file. It offers no upload, no server folder and no
Project, starts no App on the server, and refuses such requests on the
server as well; Shiny accepts no file larger than one byte. Each session
builds into a private folder below
[`tempdir()`](https://rdrr.io/r/base/tempfile.html) that is removed when
the session ends.

A server that runs the Builder's `app.R` directly (for example Shiny
Server) sets the option before the app starts:

    options(CerebroNexus.builder.examples_only = TRUE)
    shiny::shinyAppDir(system.file("builder", package = "CerebroNexus"))

Run this way the Builder has no access token, so anyone who can reach it
can use it. Each session starts background R processes; limit request
sizes in the server or proxy in front of a public demonstration (Shiny
checks the size a page declares, not the bytes it sends).

Two options, read when the app starts, keep a demonstration server from
running out of memory: `CerebroNexus.builder.examples_only_max_sessions`
(default 4) is the number of sessions one R process serves at a time,
and a visitor beyond it is told the demonstration is busy;
`CerebroNexus.builder.examples_only_idle_minutes` (default 15, at
least 1) closes a session that has seen no click, key press or scroll
for that long while no build or import runs. `Inf` turns either limit
off. A server that runs several R processes for the app allows that many
sessions in each.

A public Builder carries more risk than the Viewer, because every
visitor starts builds that use CPU, memory and disk. Run it in its own
container or process with CPU and memory limits, a small temporary
folder and no other data mounted, so heavy use does not slow down other
apps on the host. Publish its port on `127.0.0.1` only, so that the
proxy (and its request size limit) cannot be bypassed. Keep one R
process per app, which is the default of Shiny Server, because the
session limit applies to each process.

## Examples

``` r
if (interactive()) {
  launchCerebroBuilder()
  ## A demonstration with the bundled examples only:
  launchCerebroBuilder(examples_only = TRUE)
}
```
