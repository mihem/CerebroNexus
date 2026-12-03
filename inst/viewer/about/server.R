##----------------------------------------------------------------------------##
## Tab: About.
##----------------------------------------------------------------------------##

## The hero and the cards of the About page (about/UI.R, .cn-about-* in
## custom.css). Font Awesome is already loaded by the dashboard.
output[["about"]] <- renderUI({
  ## The launcher or exporter records the version in app configuration while
  ## CerebroNexus is available. Standalone bundles therefore render this page
  ## without querying (or requiring) the package at runtime.
  version <- Cerebro.options[["cerebro_version"]]
  if (
    is.null(version) ||
      !length(version) ||
      is.na(version[[1]]) ||
      !nzchar(as.character(version[[1]]))
  ) {
    version <- "unknown"
  } else {
    version <- as.character(version[[1]])
  }
  repo <- "https://github.com/mihem/CerebroNexus"
  out <- function(href, ...) {
    tags$a(
      href = href,
      target = "_blank",
      rel = "noopener noreferrer",
      ...,
      .noWS = "outside"
    )
  }
  ico <- function(icon) tags$i(class = icon, `aria-hidden` = "true")
  card <- function(icon, title, ...) {
    tags$section(
      class = "cn-about-card",
      tags$h2(ico(icon), title),
      ...
    )
  }
  tagList(
    div(
      class = "cn-about-hero",
      tags$h1(
        "CerebroNexus",
        tags$span(class = "cn-about-version", paste0("v", version))
      ),
      tags$p(
        class = "cn-about-lede",
        "A Shiny platform for exploring and sharing single-cell and spatial ",
        "transcriptomics data, with gene-expression, immune-repertoire, ",
        "trajectory and HLA-TCR analyses."
      ),
      div(
        class = "cn-about-actions",
        out(
          repo,
          class = "cn-about-btn is-primary",
          ico("fab fa-github"),
          "GitHub"
        ),
        out(
          "https://www.mheming.com/CerebroNexus/",
          class = "cn-about-btn",
          ico("fas fa-book"),
          "Documentation"
        ),
        out(
          "https://osmzhlab.uni-muenster.de/shiny/demo/",
          class = "cn-about-btn",
          ico("fas fa-circle-play"),
          "Live demo"
        )
      )
    ),
    div(
      class = "cn-about-grid",
      card(
        "fas fa-users",
        "Maintainers",
        tags$ul(
          class = "cn-about-people",
          tags$li("Michael Heming"),
          tags$li("Xuesong Wang")
        )
      ),
      card(
        "fas fa-quote-left",
        "Citation",
        tags$p("If you used CerebroNexus for your research, please cite:"),
        tags$blockquote(
          class = "cn-about-cite",
          "Michael Heming, Xuesong Wang. ",
          tags$i("CerebroNexus", .noWS = "outside"),
          paste0(" [software]. Version ", version, ". "),
          out(repo, repo),
          "."
        )
      ),
      card(
        "fas fa-scale-balanced",
        "License",
        tags$p(
          "Distributed under the terms of the ",
          out(paste0(repo, "/blob/master/LICENSE.md"), "MIT license"),
          "."
        )
      ),
      card(
        "fas fa-code-branch",
        "Origins and credits",
        tags$p(
          "CerebroNexus (CellReportBrowser Nexus) began as a fork of ",
          out("https://github.com/romanhaa/cerebroApp", "cerebroApp"),
          ", originally developed by Roman Hillje."
        ),
        tags$p(
          "The default plot palettes are a custom low-saturation set; several ",
          "colours draw on ",
          out("https://flatuicolors.com/", "Flat UI Colors 2"),
          "."
        )
      )
    )
  )
})
