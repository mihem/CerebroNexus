## multiselect.js locks a field whose one option is already chosen. Selectize
## fires option_add once per option, also when gene-selector.js adds a whole
## gene list in one call; checking every option at each of those events froze
## the Gene expression page for over a minute with 23,000 genes.

multiselect_browser <- function() {
  skip_if_no_chrome()
  browser <- chromote::ChromoteSession$new()
  evaluate <- function(code) {
    result <- browser$Runtime$evaluate(
      expression = code,
      awaitPromise = TRUE,
      returnByValue = TRUE,
      timeout_ = 300
    )
    if (!is.null(result$exceptionDetails)) {
      stop(
        result$exceptionDetails$exception$description %||%
          result$exceptionDetails$text,
        call. = FALSE
      )
    }
    result$result$value
  }
  read_js <- function(path) {
    paste(readLines(path, warn = FALSE), collapse = "\n")
  }
  shared <- system.file("www/shared", package = "shiny")
  evaluate(read_js(file.path(shared, "jquery.js")))
  evaluate(read_js(file.path(shared, "selectize", "js", "selectize.min.js")))
  list(browser = browser, evaluate = evaluate, read_js = read_js)
}

test_that("a gene list of 20,000 arrives without freezing the page", {
  page <- multiselect_browser()
  on.exit(page$browser$close(), add = TRUE)
  page$evaluate(paste0(
    "document.body.innerHTML = '<select id=\"expression_genes_input\" multiple></select>",
    "<select id=\"expression_rgb_gene_r\"></select>';",
    ## Shiny's selectInput binding, which gene-selector.js wraps.
    "const selectBinding = {name: 'shiny.selectInput', receiveMessage: function () {}};",
    "window.Shiny = {inputBindings: {getBindings: () => [{binding: selectBinding}]}};",
    "window.genes = Array.from({length: 20000}, (_, i) => 'G' + String(i).padStart(5, '0'));",
    "window.fetch = () => Promise.resolve({ok: true, json: () => Promise.resolve(window.genes)});",
    "const config = {valueField: 'value', labelField: 'label', searchField: ['label'],",
    "  maxOptions: 1000};",
    "$('#expression_genes_input').selectize(config);",
    "$('#expression_rgb_gene_r').selectize(Object.assign({allowEmptyOption: true}, config));",
    "void 0;"
  ))
  page$evaluate(page$read_js(viewer_test_path("www", "multiselect.js")))
  page$evaluate(page$read_js(viewer_test_path("www", "gene-selector.js")))
  result <- page$evaluate(paste0(
    "(async () => {",
    "const settle = () => new Promise(resolve => setTimeout(resolve, 50));",
    "document.dispatchEvent(new Event('shiny:connected')); await settle();",
    "const binding = Shiny.inputBindings.getBindings()[0].binding;",
    "const ready = el => new Promise(resolve => { const poll = () =>",
    "  el.selectize._cerebroGeneChoicesReady ? resolve() : setTimeout(poll, 5); poll(); });",
    "const genes = document.getElementById('expression_genes_input');",
    "const channel = document.getElementById('expression_rgb_gene_r');",
    "const start = performance.now();",
    "binding.receiveMessage(genes, {cerebro_gene_choices: 'list', value: ['G00001']});",
    ## A channel with a gene chosen is a single field with one item: the case
    ## that looks at its options.
    "binding.receiveMessage(channel, {cerebro_gene_choices: 'list', value: 'G00002'});",
    "await ready(genes); await ready(channel); await settle();",
    "return {ms: performance.now() - start,",
    "  genes: Object.keys(genes.selectize.options).length,",
    "  channel: Object.keys(channel.selectize.options).length,",
    "  chosen: [genes.selectize.getValue(), channel.selectize.getValue()],",
    "  locked: [genes.selectize.isLocked, channel.selectize.isLocked]};",
    "})()"
  ))
  expect_equal(result$genes, 20000)
  expect_equal(result$channel, 20000)
  expect_identical(unlist(result$chosen), c("G00001", "G00002"))
  expect_identical(unlist(result$locked), c(FALSE, FALSE))
  ## About 0.1 s; checking every option at each option_add took over 30 s.
  expect_lt(result$ms, 5000)
})

test_that("a field is locked while its one option is chosen, not after a second", {
  page <- multiselect_browser()
  on.exit(page$browser$close(), add = TRUE)
  page$evaluate(paste0(
    "document.body.innerHTML = '<select id=\"single\"><option value=\"a\" selected>a</option></select>",
    "<select id=\"expression_genes_input\" multiple><option value=\"g\" selected>g</option></select>';",
    "$('#single').selectize(); $('#expression_genes_input').selectize();",
    "void 0;"
  ))
  page$evaluate(page$read_js(viewer_test_path("www", "multiselect.js")))
  result <- page$evaluate(paste0(
    "(async () => {",
    "const settle = () => new Promise(resolve => setTimeout(resolve, 50));",
    "document.dispatchEvent(new Event('shiny:connected')); await settle();",
    "const s = document.getElementById('single').selectize;",
    "const g = document.getElementById('expression_genes_input').selectize;",
    "const state = x => [x.isLocked, x.$wrapper[0].classList.contains('cerebro-single-option')];",
    "const one = state(s), gene = state(g);",
    "s.addOption({value: 'b', text: 'b'}); await settle();",
    "const two = state(s);",
    "s.removeOption('b'); await settle();",
    "return {one, gene, two, back: state(s)};",
    "})()"
  ))
  expect_identical(unlist(result$one), c(TRUE, TRUE))
  ## A gene field can be emptied: with one option it still has two states.
  expect_identical(unlist(result$gene), c(FALSE, FALSE))
  expect_identical(unlist(result$two), c(FALSE, FALSE))
  expect_identical(unlist(result$back), c(TRUE, TRUE))
})
