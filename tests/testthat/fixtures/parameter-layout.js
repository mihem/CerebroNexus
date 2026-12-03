(page) => {
  const root = document.getElementById('shiny-tab-' + page);
  // The page bar (title, fields, actions) is the bound where a page has one;
  // its toolbar then passes its fields into the bar's row and has no box.
  const bar = root.querySelector('.cn-page-bar') ||
    root.querySelector('.cerebro-viz-toolbar, .cv-topbar, .cerebro-groups-controls');
  const visible = e => !!e && e.getBoundingClientRect().width > 0 && e.getClientRects().length > 0;
  // A field's own boxes (the three genes of the RGB co-expression field) are
  // part of it, not fields beside it.
  const fields = Array.from(bar.querySelectorAll('.cerebro-viz-primary .form-group, .cv-filters > .cv-ctl, .cerebro-groups-controls .form-group'))
    .filter(visible)
    .filter(e => !(e.parentElement && e.parentElement.closest('.form-group, .cv-ctl')));
  const boxes = fields.map(e => e.getBoundingClientRect());
  const bounds = bar.getBoundingClientRect();
  const gene = document.getElementById('expression_genes_input')?.closest('.form-group');
  const projection = document.getElementById('expression_projection_to_display')?.closest('.form-group');
  return {
    count: fields.length,
    overflow: boxes.some(r => r.left < bounds.left - 1 || r.right > bounds.right + 1) ||
      document.documentElement.scrollWidth > innerWidth + 1,
    overlap: boxes.some((a, i) => boxes.slice(i + 1).some(b =>
      Math.min(a.right, b.right) - Math.max(a.left, b.left) > 1 &&
      Math.min(a.bottom, b.bottom) - Math.max(a.top, b.top) > 1)),
    inputsFillFields: fields.every(field => {
      // The RGB field: each gene box fills its own slot.
      const slots = Array.from(field.querySelectorAll('.cerebro-rgb-select')).filter(visible);
      if (slots.length) {
        return slots.every(slot => {
          const box = slot.querySelector('.selectize-control');
          return !visible(box) || Math.abs(box.getBoundingClientRect().width - slot.getBoundingClientRect().width) < 2;
        });
      }
      const control = field.querySelector('.selectize-control, .bootstrap-select, select.form-control');
      if (!visible(control)) return true;
      // A pill in the page bar holds its label and its value: the value is
      // whole (never cut short) and the select stays inside the pill.
      if (field.closest('.cn-page-bar')) {
        const fr = field.getBoundingClientRect(), cr = control.getBoundingClientRect();
        const items = Array.from(control.querySelectorAll('.selectize-input > .item'));
        return cr.left >= fr.left - 1 && cr.right <= fr.right + 1 &&
          items.every(item => item.scrollWidth <= item.clientWidth + 1);
      }
      return Math.abs(control.getBoundingClientRect().width - field.getBoundingClientRect().width) < 2;
    }),
    fieldRows: new Set(boxes.map(r => Math.round(r.bottom))).size,
    geneVisible: !!visible(gene),
    rgbVisible: !!visible(document.getElementById('expression_rgb_layout')?.closest('.form-group')),
    geneWidth: gene?.getBoundingClientRect().width || 0,
    projectionWidth: projection?.getBoundingClientRect().width || 0
  };
}
