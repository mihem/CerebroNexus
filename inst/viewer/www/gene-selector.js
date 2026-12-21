/* Gene selectors search the whole gene list in the browser. The server sends
   the URL of the list, shared by every selector of the same genes; the list is
   fetched once and searched locally, so text typed before it arrives is
   searched when it does, and the best match of the typed text is highlighted.
   A list that arrives late cannot restore an old selection or inject the genes
   of a previous dataset. */
(function () {
  'use strict';

  var lists = {};

  function geneList(url) {
    if (!lists[url]) {
      lists[url] = window.fetch(url, {credentials: 'same-origin'}).then(function (response) {
        if (!response.ok) throw new Error('Gene list request failed: HTTP ' + response.status);
        return response.json();
      });
      lists[url].catch(function () { delete lists[url]; });
    }
    return lists[url];
  }

  function option(selectize, value) {
    var result = {};
    result[selectize.settings.valueField] = result[selectize.settings.labelField] = value;
    return result;
  }

  function ready(selectize) {
    return !!selectize && selectize._cerebroGeneChoicesReady === true;
  }

  // Reuse the same folded index across pickers. A null entry requires
  // an explicit choice, so Enter cannot take the first row by file order.
  var indexes = new WeakMap();
  function installMatching(picker, genes) {
    if (!indexes.has(genes)) {
      var index = new Map();
      genes.forEach(function (gene) {
        var key = gene.toLowerCase();
        if (!index.has(key)) index.set(key, gene);
        else if (index.get(key) !== gene) index.set(key, null);
      });
      indexes.set(genes, index);
    }
    picker._cerebroGeneIndex = indexes.get(genes);
    if (picker._cerebroMatchInstalled) return;
    picker._cerebroMatchInstalled = true;
    var refresh = picker.refreshOptions;
    picker.refreshOptions = function () {
      var text = this.$control_input.val().trim();
      var match = text && this._cerebroGeneChoicesReady
        ? this._cerebroGeneIndex.get(text.toLowerCase()) : undefined;
      if (match === undefined) return refresh.apply(this, arguments);

      // Hide Add for collisions without disabling createItem for pasted lists.
      var show = this.settings.showAddOptionOnCreate;
      if (match === null) this.settings.showAddOptionOnCreate = false;
      try {
        var result = refresh.apply(this, arguments);
      } finally {
        this.settings.showAddOptionOnCreate = show;
      }
      var choice = this.getOption(match === null ? text : match);
      this.setActiveOption(choice.length ? choice : null, false);
      return result;
    };

    // Selectize only moves from an active row. Start at either end.
    var keyDown = picker.onKeyDown;
    picker.onKeyDown = function (event) {
      if (this.isOpen && !this.$activeOption && !this.isLocked &&
          (event.keyCode === 38 || event.keyCode === 40)) {
        var rows = this.$dropdown_content.find('[data-selectable]');
        this.ignoreHover = true;
        this.setActiveOption(rows.eq(event.keyCode === 38 ? -1 : 0), true);
        return event.preventDefault();
      }
      return keyDown.apply(this, arguments);
    };
  }

  function receive(element, message) {
    var selectize = element.selectize;
    var token = selectize._cerebroGeneChoicesToken = {};
    var selected = Object.prototype.hasOwnProperty.call(message, 'value')
      ? message.value : selectize.getValue();
    var values = Array.isArray(selected) ? selected : selected ? [selected] : [];
    selectize._cerebroGeneChoicesReady = false;
    // No server search, and none of the previous list's genes. clearOptions()
    // also clears the selection silently; it is set again at once.
    selectize.settings.load = null;
    selectize.clearOptions(true);
    values.forEach(function (value) { selectize.addOption(option(selectize, value)); });
    selectize.setValue(selected, true);
    // Report the selection, as Shiny's own update does.
    if (window.jQuery) window.jQuery(element).trigger('change');
    // Not returned: Shiny waits for receiveMessage before the next message.
    geneList(message.cerebro_gene_choices).then(function (genes) {
      if (token !== selectize._cerebroGeneChoicesToken) return;
      selectize.addOption(genes.map(function (gene) { return option(selectize, gene); }));
      installMatching(selectize, genes);
      selectize._cerebroGeneChoicesReady = true;
      // Search what was typed while the list was on its way.
      if (selectize.isFocused) selectize.refreshOptions(true);
    }, function (error) {
      if (window.console) window.console.warn(error);
    });
  }

  function install() {
    if (!window.Shiny || !Shiny.inputBindings) return;
    Shiny.inputBindings.getBindings().forEach(function (entry) {
      var binding = entry.binding;
      if (binding.name !== 'shiny.selectInput' || binding._cerebroGeneChoices) return;
      var original = binding.receiveMessage;
      binding.receiveMessage = function (element, message) {
        if (!element.selectize || !message || !message.cerebro_gene_choices) {
          return original.apply(this, arguments);
        }
        receive(element, message);
      };
      binding._cerebroGeneChoices = true;
    });
  }

  window.CerebroGeneSelector = {ready: ready};
  install();
  document.addEventListener('DOMContentLoaded', install);
  if (window.jQuery) window.jQuery(document).on('shiny:connected', install);
}());
