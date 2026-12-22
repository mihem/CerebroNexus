test_that("marker selectors start together and follow valid method choices", {
  shiny::testServer(
    function(input, output, session) {
      scope <- environment()
      catalog <- reactiveVal(list(
        A = c("cluster", "sample"),
        B = "batch",
        C = character()
      ))
      sent <- list()
      session$sendInputMessage <- function(id, message) {
        sent[[length(sent) + 1L]] <<- list(id = id, message = message)
      }
      getMethodsForMarkerGenes <- function() names(catalog())
      getGroupsWithMarkerGenes <- function(method) catalog()[[method]]
      getMetaData <- function() stop("control creation must not read metadata")
      viewer_result_page_load("marker_genes", scope)
    },
    {
      session$flushReact()
      initial <- output$marker_genes_select_method_and_table_UI$html
      expect_match(initial, 'id="marker_genes_selected_method"', fixed = TRUE)
      expect_match(initial, 'id="marker_genes_selected_table"', fixed = TRUE)
      expect_match(initial, 'value="cluster" selected', fixed = TRUE)
      session$setInputs(
        marker_genes_selected_method = "A",
        marker_genes_selected_table = "sample"
      )
      expect_identical(tail(scope$sent, 1)[[1]]$message$value, "sample")
      session$setInputs(marker_genes_selected_method = "B")
      expect_identical(tail(scope$sent, 1)[[1]]$message$value, "batch")
      expect_identical(
        output$marker_genes_select_method_and_table_UI$html,
        initial
      )
      session$setInputs(marker_genes_selected_method = "C")
      expect_length(tail(scope$sent, 1)[[1]]$message$value, 0L)
      before <- length(scope$sent)
      session$setInputs(marker_genes_selected_method = "stale-method")
      expect_length(scope$sent, before)
      catalog(list(D = "new-group"))
      session$flushReact()
      updated <- output$marker_genes_select_method_and_table_UI$html
      expect_match(updated, 'value="D" selected', fixed = TRUE)
      expect_match(updated, 'value="new-group" selected', fixed = TRUE)
      expect_no_match(updated, 'value="cluster"', fixed = TRUE)
      catalog(list())
      session$flushReact()
      expect_match(
        output$marker_genes_select_method_and_table_UI$html,
        "No marker-gene methods available.",
        fixed = TRUE
      )
    }
  )
})

test_that("marker result shell distinguishes missing and empty results", {
  shiny::testServer(
    function(input, output, session) {
      scope <- environment()
      catalog <- reactiveVal(list())
      result <- reactiveVal("no_markers_found")
      reads <- 0L
      getMethodsForMarkerGenes <- function() names(catalog())
      getGroupsWithMarkerGenes <- function(method) catalog()[[method]]
      getMarkerGenes <- function(...) {
        reads <<- reads + 1L
        result()
      }
      ## The first subgroup of a table depends on whether it is grouped.
      getGroups <- function() character()
      cerebroResultTableControls <- function(...) p("Table controls")
      viewer_result_page_load("marker_genes", scope)
    },
    {
      session$flushReact()
      expect_match(
        output$marker_genes_table_or_text_UI$html,
        "not included",
        fixed = TRUE
      )
      expect_identical(scope$reads, 0L)
      catalog(list(A = character()))
      session$setInputs(marker_genes_selected_method = "A")
      expect_match(
        output$marker_genes_table_or_text_UI$html,
        "No marker results",
        fixed = TRUE
      )
      expect_identical(scope$reads, 0L)
      catalog(list(A = "cluster"))
      session$setInputs(marker_genes_selected_table = "cluster")
      expect_match(
        output$marker_genes_table_or_text_UI$html,
        "No marker genes meet",
        fixed = TRUE
      )
      result(NULL)
      session$flushReact()
      expect_match(
        output$marker_genes_table_or_text_UI$html,
        "No marker results",
        fixed = TRUE
      )
      result(data.frame(gene = "Gad1"))
      session$flushReact()
      expect_match(
        output$marker_genes_table_or_text_UI$html,
        "Table controls",
        fixed = TRUE
      )
      before <- scope$reads
      session$setInputs(marker_genes_selected_table = "stale-group")
      expect_error(
        output$marker_genes_table_or_text_UI,
        class = "shiny.silent.error"
      )
      expect_identical(scope$reads, before)
    }
  )
})

test_that("the first result table needs no bound control and binding changes nothing", {
  utilities <- viewer_test_path("utility_functions.R")
  shiny::testServer(
    function(input, output, session) {
      scope <- environment()
      renders <- 0L
      shown <- NULL
      getGroups <- function() "cluster"
      getMethodsForMarkerGenes <- function() c("A", "B")
      getGroupsWithMarkerGenes <- function(method) c("cluster", "sample")
      getMarkerGenes <- function(method, group) {
        if (group == "sample") {
          return(data.frame(sample = c("s1", "s2"), gene = c("V", "W")))
        }
        data.frame(
          cluster = factor(c("b", "a"), levels = c("a", "b")),
          gene = c("X", "Y")
        )
      }
      cerebroResultTableControls <- function(prefix, results_df, grouped) {
        p(paste("Table controls, grouped:", grouped))
      }
      eval(viewer_r_assignment(utilities, "cerebroFilterResultRows"), scope)
      cerebroResultTable <- function(results_df, ...) {
        scope$renders <- scope$renders + 1L
        scope$shown <- list(data = results_df, ...)
        DT::datatable(results_df)
      }
      viewer_result_page_load("marker_genes", scope)
    },
    {
      invisible(output$marker_genes_table)
      expect_identical(scope$renders, 1L)
      ## The first method and grouping, filtered to the first subgroup.
      expect_identical(scope$shown$data$gene, "Y")
      expect_identical(scope$shown[[2L]], "marker_genes_by_A_cluster")
      expect_true(scope$shown$number_formatting)
      expect_true(scope$shown$color_highlighting)
      expect_match(
        output$marker_genes_table_or_text_UI$html,
        "Table controls",
        fixed = TRUE
      )
      ## The controls bind with the values the table was drawn with.
      session$setInputs(
        marker_genes_selected_method = "A",
        marker_genes_selected_table = "cluster",
        marker_genes_table_filter_switch = FALSE,
        marker_genes_table_number_formatting = TRUE,
        marker_genes_table_color_highlighting = TRUE,
        marker_genes_table_select_group_level = "a"
      )
      invisible(output$marker_genes_table)
      expect_identical(scope$renders, 1L)
      session$setInputs(marker_genes_table_select_group_level = "b")
      invisible(output$marker_genes_table)
      expect_identical(scope$renders, 2L)
      expect_identical(scope$shown$data$gene, "X")
      ## The next grouping opens on its own first subgroup without waiting for
      ## its selector, and has one although it is not a group of the data set.
      session$setInputs(marker_genes_selected_table = "sample")
      expect_match(
        output$marker_genes_table_or_text_UI$html,
        "grouped: TRUE",
        fixed = TRUE
      )
      invisible(output$marker_genes_table)
      expect_identical(scope$renders, 3L)
      expect_identical(scope$shown$data$gene, "V")
      session$setInputs(marker_genes_table_select_group_level = "s2")
      invisible(output$marker_genes_table)
      expect_identical(scope$shown$data$gene, "W")
    }
  )
})
