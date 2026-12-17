##----------------------------------------------------------------------------##
## Building blocks of the inspector cards beside a page's plot
## (cerebroInspectorLayout in shiny_UI.R, the .cn-insp-* rules of custom.css).
## Gene expression and Projection both draw their cards with these; their
## server files load only when their page is first opened, so the blocks are
## sourced with the server itself. Every name goes through htmltools tags.
##----------------------------------------------------------------------------##

## A collapsible card; `count` is shown beside the title when given.
inspectorCard <- function(key, title, ..., count = NULL, footer = NULL) {
  htmltools::div(
    class = "cn-insp-card",
    `data-card` = key,
    htmltools::tags$button(
      type = "button",
      class = "cn-insp-card-head",
      `aria-expanded` = "true",
      htmltools::span(
        class = "cn-insp-card-title",
        title,
        if (length(count)) htmltools::span(class = "cn-insp-card-count", count)
      ),
      htmltools::span(class = "cn-insp-chevron", `aria-hidden` = "true")
    ),
    htmltools::div(
      class = "cn-insp-card-body",
      ...,
      if (length(footer)) htmltools::div(class = "cn-insp-card-foot", footer)
    )
  )
}

inspectorNum <- function(x) {
  htmltools::span(class = "cn-insp-num", x)
}

inspectorMuted <- function(text) {
  htmltools::p(class = "cn-insp-muted", text)
}

## A thin bar `fraction` long; in `color` when given, with a tick at `mark`
## (a fraction too) when given.
inspectorBar <- function(fraction, class = NULL, color = NULL, mark = NULL) {
  clamp <- function(x) if (is.finite(x)) max(0, min(1, x)) else 0
  style <- sprintf("width:%.1f%%", 100 * clamp(fraction))
  if (length(color)) {
    style <- paste0(style, ";background:", color, ";opacity:1")
  }
  htmltools::div(
    class = paste(c("cn-insp-bar", class), collapse = " "),
    htmltools::span(style = style),
    if (length(mark)) {
      htmltools::span(
        class = "cn-insp-bar-mark",
        style = sprintf("left:%.1f%%", 100 * clamp(mark))
      )
    }
  )
}

## Numbers as the cards print them.
inspectorFormatNumber <- function(x, digits = 3L) {
  ifelse(
    is.na(x),
    "\u2013",
    formatC(signif(x, digits), digits = digits, format = "fg", flag = "#")
  )
}

inspectorFormatPercent <- function(x) {
  ifelse(is.na(x), "\u2013", sprintf("%.1f%%", x))
}

## A card whose build fails says so in its place; the other cards still show.
## With `quiet`, one whose data is not there yet (a silent req()) is left out.
inspectorSafeCard <- function(key, title, build, quiet = FALSE) {
  failed <- function(e) {
    inspectorCard(key, title, inspectorMuted("Could not compute this card."))
  }
  tryCatch(
    build,
    shiny.silent.error = function(e) if (quiet) NULL else failed(e),
    error = failed
  )
}
