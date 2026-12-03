##----------------------------------------------------------------------------##
## Spatial inspector: what the Spatial plot shows. Pure functions; the reactives
## in obj_inspector.R feed them. The Groups and Selection cards are Projection's
## (core/inspector_groups.R): both pages draw a known set of cells.
##----------------------------------------------------------------------------##

## Plot types of the Spatial controls that colour by gene expression.
SPATIAL_INSPECTOR_GENE_TYPES <- c("ImageFeaturePlot", "Co-expression (RGB)")
## The names the Display mode control gives the plot types.
SPATIAL_INSPECTOR_MODE_LABELS <- c(
  "ImageDimPlot" = "Groups",
  "ImageFeaturePlot" = "Gene expression",
  "Co-expression (RGB)" = "RGB co-expression"
)

## The Groups card while the cells are coloured by gene expression.
spatialInspectorGeneCard <- function(plot_type, genes = character()) {
  inspectorCard(
    "groups",
    "Groups",
    htmltools::p(
      class = "cn-insp-caption",
      "Colour by ",
      htmltools::tags$strong(
        if (identical(plot_type, "Co-expression (RGB)")) {
          "RGB co-expression"
        } else {
          "gene expression"
        }
      )
    ),
    if (length(genes)) {
      htmltools::p(
        class = "cn-insp-line",
        "Genes: ",
        inspectorNum(paste(genes, collapse = ", "))
      )
    },
    inspectorMuted(
      "Set Display mode to Groups to count the groups of the cells shown."
    )
  )
}

## `view`: sections, sample, roi, plot_type, n_shown, n_total, image.
spatialInspectorSectionCard <- function(view) {
  row <- function(label, ...) {
    htmltools::div(
      class = "cn-insp-def",
      htmltools::span(class = "cn-insp-def-label", label),
      htmltools::span(class = "cn-insp-def-value", ...)
    )
  }
  given <- function(x) {
    length(x) == 1L && !is.na(x) && nzchar(x)
  }
  sections <- as.character(view$sections)
  inspectorCard(
    "section",
    if (length(sections) > 1L) "Sections" else "Section",
    count = if (length(sections) > 1L) length(sections),
    htmltools::div(
      class = "cn-insp-defs",
      if (length(sections) == 1L) row("Section", sections),
      if (length(sections) > 1L) {
        row(
          "Grid",
          inspectorNum(length(sections)),
          htmltools::span(
            class = "cn-insp-muted-inline",
            paste0(" \u00b7 ", paste(sections, collapse = ", "))
          )
        )
      },
      if (given(view$sample)) row("Sample", view$sample),
      if (given(view$roi)) row("Region", view$roi),
      if (given(view$plot_type)) {
        row(
          "Display mode",
          if (view$plot_type %in% names(SPATIAL_INSPECTOR_MODE_LABELS)) {
            SPATIAL_INSPECTOR_MODE_LABELS[[view$plot_type]]
          } else {
            view$plot_type
          }
        )
      },
      if (length(view$n_shown) && length(view$n_total)) {
        row(
          "Cells shown",
          inspectorNum(projectionInspectorCount(view$n_shown)),
          " / ",
          inspectorNum(projectionInspectorCount(view$n_total))
        )
      },
      if (given(view$image)) row("Picture", view$image)
    )
  )
}
