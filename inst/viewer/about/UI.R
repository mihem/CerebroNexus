##----------------------------------------------------------------------------##
## Tab: About.
##----------------------------------------------------------------------------##

## A hero (logo, name, version, what it is, where to go next) over a grid of
## cards (who maintains it, how to cite it, its licence, where it comes from).
## The text is built by the server (output$about) with the running version.
tab_about <- tabItem(
  tabName = "about",
  div(
    class = "cn-about",
    if (!is.null(cerebro_www_prefix)) {
      tags$img(
        class = "cn-about-logo",
        src = cerebro_asset_url("cerebronexus-logo.png"),
        alt = "CerebroNexus logo"
      )
    },
    htmlOutput("about", class = "cn-about-body"),
    actionButton("browser", "browser"),
    tags$script("$('#browser').hide();")
  )
)
