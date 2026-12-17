##----------------------------------------------------------------------------##
## Tab: Gene ID/symbol conversion
##----------------------------------------------------------------------------##

## A gene symbol in either table opens it in the Gene expression tab: the
## server switches tabs, and the gene goes in the selector once it has its gene
## list (as Marker genes' gene panel does).
gene_id_conversion_script <- tags$script(HTML(
  "
(function () {
  function showGene(gene) {
    var attempts = 0;
    (function apply() {
      var element = document.getElementById('expression_genes_input');
      var selectize = element && element.selectize;
      if (!window.CerebroGeneSelector || !window.CerebroGeneSelector.ready(selectize)) {
        if (++attempts < 600) setTimeout(apply, 50);
        return;
      }
      var option = {};
      option[selectize.settings.valueField] = gene;
      option[selectize.settings.labelField] = gene;
      selectize.addOption(option);
      selectize.setValue([gene]);
    })();
  }
  document.addEventListener('click', function (event) {
    var example = event.target.closest && event.target.closest('.cn-gid-example');
    if (example) {
      var box = document.getElementById('geneIdConversion_query');
      if (box) {
        var organism = document.getElementById('geneIdConversion_organism');
        box.value = example.getAttribute(
          organism && organism.value === 'mouse' ? 'data-mouse' : 'data-human');
        window.jQuery && window.jQuery(box).trigger('change');
        box.focus();
      }
      return;
    }
    var link = event.target.closest && event.target.closest('.cn-gid-gene');
    if (!link || !window.Shiny) return;
    event.preventDefault();
    var gene = link.getAttribute('data-gene');
    Shiny.setInputValue('geneIdConversion_open_gene',
      { gene: gene, at: Date.now() }, { priority: 'event' });
    showGene(gene);
  });
}());
"
))

tab_gene_id_conversion <- tabItem(
  tabName = "geneIdConversion",
  div(
    class = "cn-page-bar",
    cerebroVizPageHeader(
      "Gene ID conversion",
      "geneIdConversion_info",
      "Map Gencode, Ensembl and Havana IDs to gene symbols, or convert a list at once."
    ),
    div(
      class = "cerebro-viz-toolbar cn-gid-toolbar",
      div(
        class = "cerebro-viz-primary",
        selectInput(
          "geneIdConversion_organism",
          "Organism",
          choices = c("Mouse" = "mouse", "Human" = "human")
        ),
        selectInput(
          "geneIdConversion_scope",
          "Genes",
          choices = c("All genes" = "all", "In this data set" = "dataset")
        )
      )
    )
  ),
  fluidRow(
    cerebroBox(
      title = boxTitle("Convert a list"),
      div(
        class = "cn-gid-batch",
        div(
          class = "cn-gid-batch-input",
          textAreaInput(
            "geneIdConversion_query",
            label = "Gene symbols or IDs",
            placeholder = "One per line, or separated by commas or spaces",
            rows = 5,
            resize = "vertical"
          ),
          div(
            class = "cn-gid-batch-hint",
            tags$span(
              "Matched by symbol (any case), Ensembl, Gencode (with or without version) or Havana ID."
            ),
            tags$button(
              type = "button",
              class = "cn-gid-example",
              `data-human` = "CD3E\nMS4A1\nENSG00000105374.9\nLYZ",
              `data-mouse` = "Cd3e\nMs4a1\nENSMUSG00000069516\nLyz2",
              "Try an example"
            )
          )
        ),
        uiOutput("gene_id_batch_UI", class = "cn-gid-batch-result")
      )
    )
  ),
  fluidRow(
    cerebroBox(
      title = boxTitle("Reference table"),
      uiOutput("gene_info_UI", class = "cerebro-result-slot")
    )
  ),
  gene_id_conversion_script
)
