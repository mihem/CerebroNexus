# CerebroNexus 8.6.0

- **Gene ID conversion converts a pasted list.** Paste gene symbols or IDs (one per line, or separated by commas or spaces) and each is matched by symbol in any case, Ensembl ID, Gencode ID with or without version, or Havana ID; terms without a match are listed, and the result can be copied or downloaded. The organism now follows the data set instead of always starting on mouse. Genes the data set has are marked in both tables, can be shown alone, and their symbols open them in the Gene expression tab. The page has the same heading and toolbar as the others, denser rows, and IDs in a monospace face.
- **The composition card follows Colour by.** It used to count cell types whenever the data set had them, so a plot coloured by cluster showed a card by cell type. It now counts the groups the plot is coloured by, falling back to cell type, on every page and in Linked views. The card also has a strip showing the whole selection at once, a quieter header, and keeps its title, count and strip when collapsed.
- **Marker genes' overview fills its space and labels its axes.** The volcano plot names its fold-change and adjusted p-value axes, and the summary sits beside it instead of leaving half the panel empty. The plot is laid out at the size of its box, so it fills the height beside the figures instead of leaving a band empty below it, and gene labels that would overlap at that size are left out, in the PNG too.
- **Colour management is compact.** One line per level with a small swatch and its hex code, a strip with each group's whole palette (near colours stand out side by side), long groups scrolling inside their card, and cards packed in columns.
- **Motion is consistent.** Nothing bounces any more (the three springy transitions ease out like the rest), the entries a legend's "Show more" opens fade in, and the selection bar rises into place when it appears. Transitions share one set of durations and easings. Panels settle into a new layout instead of jumping when Split by or Columns changes, controls that appear or disappear ease in and out, nested tabs and legends fade in, and the sidebar slides without the pictures of Linked views flickering. Reduced-motion settings are respected.
- **Dropdowns are as wide as their longest option**, from 140 px, and gene selectors as wide as what they show. Fields whose options carry an explanation line (Network scope and Colour by on HLA & TCR motifs) are as wide as the option names, with the open list wide enough for the explanations. Immune repertoire's dropdowns, which opened the browser's own menu, now look and open like those of every other page, keeping their None and Default choices. Its figures (Abundance, Diversity, Homeostasis and the others) sit in the same titled white card as every page's plots instead of straight on the page background. Their legends sit above the card, as the cell views' do, instead of inside the plot on its right, and still hide or show a series on a click; Paired Scatter's Pair by and group fields are as wide as their choices. Every Plotly figure of the page (Diversity, Paired Scatter, Clone Sharing, Compare, SizeDist) is drawn as its charts are: no frame round the panel and no title in the plot, 12 px ticks and 13 px axis titles, the light grid (none across a category axis), axis lines on two sides without tick marks, and SVG and PNG downloads shown on hover instead of Plotly's selection tools; dragging zooms. A legend of many entries (Compare's clonotypes) keeps three rows behind a Show all button. Cross-view highlight and Sync zoom are dropdowns, labels in Linked views match other pages, Panel shape and Clonal layout are light segmented controls, and the loading card no longer shows a second progress bar in the corner.
- **Result tables share one look.** Bar cells use the accent colour, group columns show a coloured dot, numbers are set in a monospace face, and logical columns show small true/false badges, in DataTables and in the selection table alike. The table switches sit in one compact row with shorter labels.
- **Marker genes is laid out as one structured page.** Boxed figures sit beside a segmented subgroup rail and a framed volcano plot, a line states how many markers are shown and for which subgroup, the table has a row of column-group headers, and the heading offers full screen and a PNG download of the volcano plot.
- **Most expressed genes and Enriched pathways get the same overview.** Above the table, a subgroup rail with row counts, boxed figures of the rows shown (distinct genes and the top gene by the active metric; terms, how many have an adjusted p-value below 0.05, the most significant term and the number of databases) and a line saying what is shown. A figure whose column the table lacks is left out. Both headings have a full-screen button, hidden where the browser has no full screen.
- **Gene expression and Projection have an inspector beside the plot.** A panel closed by default opens with a round button on the plot column's edge, matching the sidebar's, with the same gap on both sides of the plot; it only computes while open. On Gene expression it summarises each selected gene in collapsible cards: expression intensity, its marker statistics, expression by cluster and by sample, and the genes most co-expressed with it among the data set's most expressed genes. On Projection it lists the groups of the current colouring with cell counts and the plot's colours, compares a selection with the cells shown, and shows the view settings; counts follow the cells the plot draws, including sampling, filters and groups hidden in the legend. Dropdowns in the panel match the rest of the app.
- **Projection puts the plot first.** The title, its info, the projection and colour controls (as compact pills), the panel shape and the actions share one bar; the page's description moves into the info. The legend sits inside the plot's card and a single pane no longer repeats the embedding's name. The selection status floats over the bottom of the plot: a quiet hint before a selection, then a dark bar with the count, the composition, Focus and Clear. The inspector (on every page) is one layer, sections divided by hairlines rather than cards in a card, with sentence-case titles, regular digits, the selection's count as its headline and one sentence that reads the selection ("Only T cells, 2.9× their share of the cells shown").
- **Every plot page now has that layout.** Gene expression, Linked views, Trajectory, Spatial, Trekker, Immune repertoire and HLA & TCR motifs put their title, controls and actions in one bar of pills, with the selection status floating over the plot. A single plot and its legend share one card; Linked views keeps a card per panel and shows its live line (cells and linked spaces) under the bar. The network legend of HLA & TCR motifs sits inside the plot's card. Marker genes, Most expressed genes, Enriched pathways and Extra material take the same bar (title, info, choices as pills, actions) above a result card that no longer repeats the title. A view with nothing to draw shows its reason as a quiet card and no selection hint. Colour management and Gene ID conversion (its organism and gene set as pills) take the bar too, and Linked views' Clonal layout switch matches the Wide / Square switch beside it.
- **The bar starts with the page's controls.** The title repeated the sidebar's highlighted item, so it shows only when the sidebar is collapsed, on a phone, or in full screen (it stays the page heading for screen readers). The info button joins Share and Settings at the right end. A chosen segment (Wide / Square, Clonal layout) is drawn like the chosen subgroup: white with an amber edge and amber text. The RGB co-expression field is one pill with each channel's dot and gene, and on a phone the fields take their own rows below the title.
- **Groups takes the page bar, and several plots each get a card.** Genes shown as separate panels (and other multi-plot views) sit in cards of their own under one legend, the colour scale is a legend chip like the categories, and a scale shared by several genes is labelled as such instead of after the first gene. Enlarge shows on the plot under the pointer, and not at all where there is only one plot. A single plot starts right under its legend: its header row, empty there, no longer leaves a band above the plot, and the plot takes that height. A legend of more than 30 entries (plots and the figure cards alike) shows the first three and "Show more"; open, it lists them all with "Show less" at the end, a very long list scrolling. The Linked views hint ("Drag in any view to create an active cohort...") has a close button: it shows on every visit until it is closed, which the browser remembers. While a view is enlarged nothing floats over the plots (the "Enlarged view ... Back to overview" strip covered the enlarged view's bottom and, on a phone, the other views): the view's own Restore button goes back.
- **Charts use the window's height.** The summary charts (Groups, Trajectory, Gene expression, the selected-cells plots) were 400 px tall wherever they were; each now takes the window's height below a page's bar, a card's title and its tabs, never less than 400 px. A chart alone on a page (Groups with one grouping variable) fills it; charts in a column take about a screen each. Charts with a height of their own (Immune repertoire's, which fill their box; Expression in selected cells, which grows with its genes) keep it.
- **On a phone, the sidebar opens from the menu button again.** A square with three bars at the top left, as intended; the desktop's round edge button, whose rule applied at every width, had replaced it with a circle at the top of the page. The panel shape switch (Wide / Square) keeps the bar's size on a touch screen, as info, Share and Settings beside it, instead of growing to 44 px.
- **Separate panels takes any number of genes.** Each gene gets its own panel however many are chosen: once the panels would fall below their smallest size the grid adds rows and the page scrolls, as Linked views and the Spatial grid do (it used to fall back to the mean above nine genes). Only a 3D projection still shows the mean, and a pill in the bar says so while Panel colours, with no panels to colour, is hidden. The switch, info and actions stay on the bar's first row when the fields wrap.
- **Dropdowns no longer cut their options short.** An open list is as wide as its longest option (up to the window), an option longer than that wraps instead of ending in an ellipsis, and a list opened near the right edge moves left to stay in view. Linked views' fields no longer scroll sideways. A field shows its value at full length up to 480 px.
- **About is a page, not a list.** The logo, the name with its version, what CerebroNexus is and buttons to GitHub, the documentation and the live demo open the page; the maintainers, how to cite it, its licence and its origins and credits follow as cards.
- **The full-screen button of Marker genes, Most expressed genes and Enriched pathways works in every browser.** Some embedded browsers report full screen as available but never answer the request, so the button did nothing; the page now fills the window there instead, and the button or Esc brings it back.
- **The sidebar is grouped in the order of an analysis.** Data info, then Explore (Projection, Gene expression, Groups, Linked views), Results (Marker genes, Most expressed genes, Enriched pathways, Extra material), Specialised (Trajectory, Spatial, Trekker, Immune repertoire, HLA & TCR motifs) and Tools (Gene ID conversion, Colour management, About), each under a small label. Gene expression moves up beside Projection. A group whose pages the data set does not have shows no label.
- **Linked views, Trajectory, Spatial, Immune repertoire and HLA & TCR motifs have the inspector too.** In Linked views it counts the groups the panels are coloured by over all cells, compares the selection made in any panel with the whole data set, and lists the data set's projections and spatial sections. On Trajectory it shows the method, the share of cells with a pseudotime and its range, the states in pseudotime order with their median pseudotime, and the selection's pseudotime and states. On Spatial it shows the groups of the cells drawn and the selection as on Projection, and the section, sample, region and display mode. On Immune repertoire, beside every sub-tab, it describes what the Clonal projection draws: the receptor's cells and clonotypes, cells per clone-expansion level in the projection's colours, the largest clonotypes, and for a selection its expansion levels against all the receptor's cells and its largest clonotypes. On HLA & TCR motifs, beside the Motif Network, it shows the network drawn (chain, scope, CDR3 nodes, links, motif clusters, observations), the largest motif clusters named as in the legend with their lead CDR3, and the selected motifs. In wide windows, while an inspector with a Selection card is open beside the plot, the selection bar keeps the count, Focus and Clear and leaves out the main group's share and the view the selection was drawn in. On every page the open inspector now starts and ends with the plot's card instead of the legend row above it, has the card's corners, and its toggle sits on the inspector's own edge, as the sidebar's does. Opening or closing it narrows or widens only the plot's cards: the help text, sub-tabs and legend above them keep their width and place. The column takes clicks only on its toggle and its card, so sub-tabs it lies beside (Isotype, Paired Scatter, Clone Sharing on Immune repertoire) stay clickable. Its toggle stays within the card's height, so a tall legend above the plot no longer leaves it beside the legend.
- **The data set field stays one row when opened**, and its list fits the sidebar: the typing caret used to wrap under the name, and a list as wide as its longest name was cut off at the sidebar's edge; long names now wrap.
- **Smaller fixes across pages.** Spacing is one rhythm: the cards under a plot (Plot and Table of selected cells) sit 12 px from it and from each other instead of touching it, About's and Colour management's cards are 12 px apart (About's in two columns that fill on their own), every card head is 51 px with its info button on the title's line and its collapse button centred on the title. On a phone a chart's legend sits under the plot in rows (beside it, its title was cut), the selection bar and Linked views' hint sit under the plots instead of over the last one, and Linked views' GPU note wraps instead of being cut. The panel shape switch starts its row at the left and a result page's info button joins its actions, the composition card under the plot is as wide as the bar below it, and a touch screen shows no keyboard shortcut hints. A Bootstrap row in a page bar no longer pushes the bar's first field 8 px to the right (Marker genes' Method). Gene ID conversion's tables have one Download menu like every result table, HLA & TCR motifs' analysis download sits at the end of its sub-tabs instead of on a row of its own, and About's cards are as tall as their text. Data info no longer stacks its page name over the data set's (the name shows, as on every page, with the sidebar collapsed). Gene expression says "Choose a gene in the bar above" over its grey cells until a gene is chosen. Colour management's bar has a filter that narrows the cards to the levels whose name or colour matches. About's links are in the accent colour instead of the browser's blue. Groups' Show table switch is a field of the bar's height instead of a bare switch out of line. Share is left out where there is nothing to share yet (HLA & TCR motifs before a network) instead of shown greyed. Immune repertoire's line on what a sub-tab shows is quiet text instead of a grey box, and Gene ID conversion's IDs are no longer greyed as if disabled.
- **Linked views' bar is one row.** The projection field with its chips is as tall as the other fields, Cross-view highlight is labelled Highlight and Clonal layout Clones (the full name on hover), and the panel shape and the actions stay on the fields' row instead of a second one. The note of a browser without a GPU sits at the right of the meta line under the bar instead of on a row above it, its link in the accent colour.
- **Result tables have one row of tools.** Column visibility and Download, the switches and the search share one row instead of three, the switches have the same short labels on every page (Auto number format, Highlight values, All subgroups), and a table's page size is the app's field instead of the browser's. A stored result's column names read as words ("cell type", "p val adj"); downloads keep the data's names, and tables whose columns are a group's levels show them as they are. Most expressed genes shows its stored score with four significant digits instead of seventeen, and its metric field sits beside its label with a one-line explanation; another grouping variable no longer rebuilds its controls and empty table (a spinner and fields sliding over the figures), as Marker genes' stay in place. A figure's label above a result takes a second line instead of being cut ("MAX AVG_LOG…"), and its value stays on one line instead of breaking at its minus sign.
- **The sidebar shows all its pages, and its toggles sit at the top.** In a short window the menu scrolls above Preferences with a soft shade at the edge that has more (Gene ID conversion and Colour management were cut off behind Preferences), and opening a page from elsewhere scrolls its item into view. The sidebar's round toggle sits on the page bar's row and the inspector's 16 px into the plot card's top, instead of halfway down over menu items and the plot; collapsed, the page keeps clear of the sidebar's toggle. Menu icons are one quiet slate, amber for the open page, instead of a colour per page, and the hidden "Skip to content" link no longer casts a grey smear above the logo.
- **A selection opens the inspector and offers what to do next.** Selecting cells on Projection, Trajectory, Spatial, Immune repertoire or Linked views opens the page's inspector beside the plot (once per selection, on wide windows; closing it keeps it closed until the next selection). Under the Selection card, buttons take the same cells to Gene expression or Linked views, open Marker genes on the group most of the selection belongs to, or save the cells' IDs as a CSV file. The composition card stays on every page, compact: its count, collapse button and bars, without the "Composition" title and the "Selected cells · by ..." line. It waits above the selection bar instead of beside it, and in Linked views over the enlarged view instead of a view Enlarge made small. While the inspector is open the status bar shows only the count with Focus and Clear; the View card counts the cells shown in one row, with the "% of cells" setting beside it only when it leaves cells out.
- **The selection bar is a small light pill.** It was a dark bar as wide as Linked views' hint, which shares its place, and covered the bottom of the plots. It is now as wide as what it says (the count, the main group's share and Linked views' cells per space) with small Focus and Clear, 36 px tall; "From UMAP" is left out, and on a phone the bar keeps the count and its actions. Where it covers data it can be dragged anywhere over the plot by its grip or text (each page keeps its place for the session); a double click puts it back.
- **Loading shows the shape of the page.** The first paint is the app's frame in grey (sidebar, a bar of fields and a card) with the logo and status, instead of a logo alone. A page opening draws grey pills for its fields and a shimmering card for its plot, or grey rows for its result, until its content arrives; the selection hint waits for the plot. A page still loading after a moment shows its plot's or result's shape (legend chips and plot, or subgroups, figures and rows) with one small status line, instead of a spinner card over an empty area. A result being recomputed keeps showing the last one at full strength, with a thin amber line running along its top, instead of fading.
- **Cmd+K (Ctrl+K) jumps to a page or a gene.** From anywhere, or with the Search button under the data set, a box lists the pages the data set has and, as you type, its genes (names that start with what you typed first); arrows move, Enter opens a page or the gene in Gene expression, Esc closes.

# CerebroNexus 8.5.22

- **The Spatial page's Sample field follows the section shown.** With one
  section shown, the Sample field listed the samples of every section, while
  the Sections field chose the section. Choosing a section of another sample
  left the field on the old one: it read S01 over section S24, and the page
  took its ROI and Split by choices from S01's section. The field now lists
  the samples of the section shown, and appears only when that section holds
  more than one sample (several tissues on one slide). A section of one sample
  is shown whole, without the field.

# CerebroNexus 8.5.21

Fixes for the points CRAN's review of 8.0.0 raised, so later versions can be
submitted as they are. The same fixes go into the 8.0.0 resubmission.

- **Nothing the package runs in the user's R session assigns objects in
  `.GlobalEnv` any more, and no code sets a seed or writes to
  `.Random.seed`.** The few places that still draw random numbers (for
  example a random subset of cells to plot) use R's generator as usual, so
  they follow the user's own seed.
  - The HLA & TCR motif network is laid out without random numbers: each
    motif is laid out on its own (Kamada-Kawai, started from a circle) and the
    motifs are packed in rows, largest first. The picture stays the same for
    the same data, and the layout is much faster (0.9 s → 0.02 s for the HLA &
    TCR demo).
  - The Immune repertoire help examples draw their synthetic data from their
    own small generator instead of `set.seed()`.
  - The Builder previews and Moran's I take evenly spaced cells instead of a
    seeded random sample.
  - The demo app (`shiny::runApp(system.file(package = "CerebroNexus"))`) and
    the Apps from `createShinyApp()` kept `Cerebro.options` (the Apps: their
    whole Viewer code) in `.GlobalEnv` when started with `shiny::runApp()`.
    They now keep it in the App's own environment.
  - A Viewer App puts the sidecar readers into `.GlobalEnv` only on a host
    without CerebroNexus installed (PR #308), no longer whenever the package
    is not loaded yet.
- **Documentation.** The description spells out TCR and HLA. The
  `extractMonocleTrajectory()` example runs (in `\donttest{}`) on a small
  CellDataSet instead of `\dontrun{}`; monocle's own `orderCells()` no longer
  runs with the current igraph. Examples that need a package from Suggests
  check for it with a visible `if (requireNamespace(...))` instead of
  roxygen's `@examplesIf`, which hid the check. Commented-out code is gone
  from the `addImmuneRepertoire()` example, and the Seurat workflow vignette
  writes its `.crb` to `tempdir()`.

# CerebroNexus 8.5.20

- **Removing one of two genes leaves the other, and no gene takes its place.**
  A field with two or more items shows its first chip and a count; its list
  starts with every chosen item and a cross. A cross removes its item when the
  button goes down. With one item left the list goes away and the options
  move up, so another gene was under the pointer when the button came up.
  Selectize chooses an option on mouseup as well as on click, and only the
  click was dropped: that gene was added in place of the removed one. Both are
  dropped now. The cross on the field's own chip did nothing while the field
  held several items: pressing it opened the field, which hides its chips, so
  the click missed the cross. It now removes its item without opening the
  field. This holds for every such field (genes, sections, Linked views'
  embeddings); a test presses each cross with the mouse.

# CerebroNexus 8.5.19

- **The Gene expression page no longer freezes the browser on a data set with
  many genes.** 8.5.18 locks a dropdown whose one option is already chosen,
  and checked for that at every option Selectize added. The gene fields get
  the whole gene list in one call, so each of its options went through all
  options added before it: with 23,000 genes the page stopped answering for
  over a minute when Gene expression was first opened, and a channel field
  with a gene chosen did the same. The check now runs once after such a call,
  and does not list the options of a field that cannot be locked. Adding
  20,000 genes takes about 0.1 s instead of over 30 s; a test keeps it so.

# CerebroNexus 8.5.18

- **Split by: any 2D projection can be cut into side-by-side panels.** Pick a
  categorical metadata column (2 to 500 groups, such as `condition`, `disease`
  or `sample`) in the new **Split by** control, set **Columns**, and tick
  **Sync zoom** to pan and zoom all panels together. The panels share axes and
  colour scales, so groups compare directly. It is on the Projection, Gene
  expression (Mean expression, Separate panels and RGB co-expression) and
  Trajectory pages (the trajectory path is drawn on every panel), on the Linked
  views 2D embeddings (the choice is kept when a view is shared), and on the
  Immune repertoire Clonal projection, where "Group results by" is now
  "Split by". Up to 100 groups are drawn. A "Groups" field right of
  Split by (all pages with Split by except Clonal projection) offers All groups,
  the default, or one group, which then shows alone after the leading panels;
  a group past the limit is reached the same way, and a note stays under the
  field while groups are left out; a new Split by column starts again at All
  groups. On Clonal projection the Group filters in Settings pick the groups. The limits (100 panels, 500 levels)
  are set once in R and sent to every page, Linked views included. A 3D projection stays
  one plot and says so. The cells are split in the browser from coordinates
  already sent, so large data sets stay responsive. Clonal projection used to
  fall back to one ungrouped plot above 12 groups; it now shows the first 100.
  The Columns field offers only what can be used: no more columns than panels,
  and no more than fit at the minimum panel width, so 3 panels give 1 to 3.
  The same holds for the Columns field of Linked views.
  Two panels come first so the global view is not lost when the projection
  is cut up: every cell coloured by the Split by column (its own colour row
  sits under the legend), then every cell as the page colours it ("All
  cells"; on Linked views, the unsplit embedding), followed by one panel per
  group. They are extra to the groups and count only against a browser's
  lower panel cap.
  The embedding the Spatial gene preview draws beside the sections now holds
  every chosen section, not the first six, from one read of the gene.
  Restoring a Linked views state that had a zoomed Split by panel no longer
  fails with "invalid view lens".
  On Linked views the Split by colour row under the legend and the extra
  all-cells panel before the embedding are left out when Colour by is the same
  column (the embedding is that panel), and the Groups field lines up with the other
  controls on every page.
  The Immune repertoire dropdowns (plain selects, as selectize drops the
  options of fields rebuilt in hidden panels) now get selectize in the
  browser, from the options they hold, so they look the same and open the
  same amber list as the dropdowns of the other pages.
  The group picked in Groups belongs to its page: Projection, Gene expression,
  Trajectory and Linked views no longer share it when they split by the same
  column. The field fades in when a split starts and its border breathes in
  amber three times (not with reduced motion).
  Linked views names its embedding panel "umap", not "umap (expression)",
  which read as if it were coloured by expression whatever Colour by said.
  The colour legend names its column ("cell_type:"), as the Split by row
  under it does.
  The cell count in a panel's title ("1,000 cells") is lighter and smaller than
  the name. The tool column of a short panel is no longer split into two
  columns: it starts lower by less under the small minimap and, where it still
  does not fit, its buttons are drawn tighter before it wraps.
  A dropdown with only one option (such as Projection when a data set has one
  embedding) is locked and drawn greyed, with a lock and "only one" after
  its value, on every page, so it reads as fixed rather than broken. Fields
  that can be emptied or toggled (genes, background images, sections, an
  option such as None) are never locked.
  On Spatial, Embedding now follows Sections, and Columns and Sync zoom end the
  fields. Settings no longer repeat what is already on the page: "Keep plots
  square" (the toolbar's Panel shape switch) and Gene expression's "Highest
  expression on top" (Preferences) are not drawn twice, and a section with
  nothing to show loses its heading. The Trajectory Settings drawer showed no
  Appearance or Data controls (point size, opacity, border, % of cells); it
  draws them now.
  The multi-select fields that choose panels (Linked views' Projection and
  Sections, Spatial's Sections) stay open while you remove items from their
  Chosen list: Selectize took a click there for one outside the field and
  closed it, so removing many took a reopen each time. They also keep at least
  one item, so the page no longer ends up with no views and a Loading message
  that never goes away.
  Pointing at an item of the Chosen list rings its panel, and shows a card
  with the panel's coordinates alone (a Background images item shows its
  picture instead), its row and column, and a small map of the layout
  that marks what is on screen, so a panel scrolled out of sight can be found.
  The options not chosen yet have the card too (a projection or section drawn
  small, or the picture itself), on Linked views and Spatial; a section of
  Spatial not chosen yet is drawn from a sample of its positions the server
  sends when it is pointed at, in one colour.
  A picture of the Spatial grid's Background images that is not shown yet
  has its card too: the server sends the picture when it is pointed at.
  The Background images field always offers None.
  Removing an item with its cross in the Chosen list no longer chooses the
  option that moves under the pointer (genes were re-added as one was removed),
  and the gene fields show "N chosen · None" to clear them in one click.
  Pointing at a gene in a gene list (Gene expression, Linked views and Spatial,
  including the RGB channel boxes) shows the card with the gene's expression on
  the plot, or on the section on the Spatial page, beside the embedding when
  the page shows one, on the same colour scale (a sample of the cells, asked of
  the server once per gene and frame, after the pointer rests for a moment).
  The count with All and One now shows from two sections (it needed three), and
  the Projection field has it too.
  Columns, the least used field, ends the dropdowns on Linked views and Spatial
  (Spatial's follows Embedding), as it already did on the other pages.
  On Linked views the Gene(s), Panel colours and RGB channel fields now sit right
  beside Colour by. These, and the Gene and RGB channel fields of Spatial and
  Gene expression, slide in and breathe twice (a soft ring, even all round) when
  a change the reader makes brings them up, whether the page shows them or the
  server draws them (Panel colours), unless they have asked for less motion.
  The gene fields are 220 px wide on every page and their list opens as wide as
  the box (it was 280 px under a 140 px box).
  A multiple-choice field holding one item is as wide as its chip needs, like
  one holding many (it kept a 220 px floor), and the chip of a field that must keep
  its last item has even padding without the cross.

# CerebroNexus 8.5.17

- **The Windows and macOS checks use the current Bioconductor release.** pak
  took the Bioconductor version built into R, and R 4.6.2 says 3.23, although
  Bioconductor 3.24 (also for R 4.6) came out on 2026-11-26. In 3.23,
  scRepertoire still needs evmix, which CRAN archived on 2026-11-30, so these
  checks could not install their packages. A step now asks BiocManager,
  Bioconductor's own installer, for the current release for the running R and
  passes it to pak. No version is written into the workflow. The Linux checks
  use the Nix snapshot and were not affected.

# CerebroNexus 8.5.16

- **The documentation home page opens with a landing section (#271).** Above
  the README it shows the logo, the name and two cards: the Viewer and the
  Builder, each linking to its live demo on osmzhlab (the Builder with example
  data only). The section follows the site's light and dark mode and stacks
  the cards on a phone. The README, on GitHub and on the site, now shows a
  Viewer and a Builder screenshot side by side, each linking to its live demo,
  in place of the single Viewer screenshot. Under the intro, a short list names
  what CerebroNexus does; the note on its cerebroApp origin and the
  Nix tests moved to a new About section near the end.

# CerebroNexus 8.5.15

- **A hung test shard fails after 30 minutes instead of six hours.** Twice in
  CI (PR #314 shard 1, PR #302 shard 3) every test file finished and the R
  process then never exited, with Chrome and R processes still running. The
  test step now has a 30-minute limit (a shard takes 8-15 minutes). When a test
  process or parallel worker ends, the tests kill every process they started
  and left running, and the generated-App tests stop their shared App server
  and browser when their file ends, not when the worker ends. Tests only; the
  package is unchanged.
- **A Builder worker test no longer fails now and then.** "A quarantine ends
  once the lost processes are gone" searched for its sleeper process right
  after starting it; on a busy machine the search could run before the
  sleeper's environment held the marker, find nothing, and leave it running.
  The test now waits until the sleeper can be found.

# CerebroNexus 8.5.14

- **An examples-only Builder for public demonstrations (#272).**
  `launchCerebroBuilder(examples_only = TRUE)` starts a Builder in which
  visitors can only load the bundled examples, configure and build them, and
  download the result as a `.zip` file; a server that runs the Builder's app
  directly sets the option `CerebroNexus.builder.examples_only` instead. The
  page offers no upload, server folder, Project or **Open App**, and the
  server refuses such requests too. Each session builds into its own
  temporary folder, keeps only its latest build there, and removes the folder
  when it ends. One R process serves at most 4 sessions at a time and tells
  further visitors to try again later
  (`CerebroNexus.builder.examples_only_max_sessions`), and it closes a session
  that has had no click, key press or scroll for 15 minutes while no build or
  import runs (`CerebroNexus.builder.examples_only_idle_minutes`). Shiny's
  upload limit trusts the size a page declares, so a public demonstration
  should also limit request sizes in the proxy in front of it. The docs now also
  advise running the demonstration in its own container with resource limits and
  its port on `127.0.0.1` only. A page that sends the hidden "build again"
  request still gets the cleanup of earlier builds first, and a test fails when
  a file input is added to the Builder without being refused in this mode.

- **The Builder's example gallery shows real data.** The synthetic Complete
  Viewer and Trekker examples are gone from the gallery (they stay in the
  catalog for the tests). **Load example datasets** now loads three real 10x
  Genomics data sets (CC BY 4.0): the Visium breast cancer crop as before, a
  Xenium mouse brain section (2,000 cells, 248 genes, read with Seurat's
  `LoadXenium()`, with its DAPI image aligned) and PBMC with TCR and BCR
  (1,000 cells, 2,000 variable genes, receptors in the metadata as scRepertoire
  writes them). The Xenium and PBMC cells are those of the Viewer demos "Mouse
  brain (Xenium)" and "PBMC - Full (T+B)". Together the new files are about
  2.6 MB; like the Trekker and Visium examples they are not in the package and
  are downloaded the first time. Demo files now download from the release of
  the installed version, so no tag is written down any more, and the cache
  keeps a file across updates while its MD5 sum matches.
  `data-raw/build_builder_real_fixtures.R` downloads the public 10x files
  and rebuilds them (`data-raw/builder_fixtures.md`).

- **Tidier Builder layout.** In Viewer appearance, each page's own on/off
  settings (Spatial outlines, pseudotime trend lines) join the checkbox row,
  notes use the small hint style across the full width, and the two
  subheadings look like headings. Spatial alignment shows "Store images" as a
  card like Image settings, with its radio buttons no longer cut off; "Cells
  shown (%)" no longer runs under its slider, and Sample and FOV have a gap.
  The demonstration Builder no longer offers to add tables under Extra
  material.

# CerebroNexus 8.5.13

- **Selection works on a touch screen.** The Viewer's projection panels started
  every drag (lasso, box, pan, 3-D rotation) on a mouse event, which a phone
  does not send while a finger moves, and the page took a one-finger drag for a
  scroll, so only a tap (one cell) could select. The drags now run on pointer
  events: a mouse, a pen and a finger share one path, one finger at a time. A
  second finger or a cancelled gesture drops the drag without selecting, and a
  tap that wobbles by a few pixels is still a tap. Once a tool is chosen the
  plot sets `touch-action: pinch-zoom`, so one finger runs the tool and two
  fingers still pinch-zoom the page. Mouse behaviour is unchanged.
- **On a phone, a tablet or a small window the plot toolbar is one button, and
  a finger scrolls the page.** The hover column of icons covered much of a small
  plot, and a touch screen has no hover. Up to 768 px wide, or when the main
  pointer is a finger (a phone or a tablet, in any orientation), each panel
  shows a single Tools button that opens a small panel of labelled tools (Box,
  Lasso, Pan, Rotate, Zoom in and out, Focus, Reset, Clear, Save). The panel opens
  where it fits on screen: under the button, or over it near the bottom. The
  button sits in the plot's header, right of Enlarge, while the title leaves
  room for it; a title too long for that sends it over the plot's top right
  corner, where it can be dragged out of the way of the data.
  A swipe that starts on a plot scrolls the page, so it no longer draws a
  lasso; a tap still picks a cell. Choosing Box or Lasso lets one drag draw it
  and then returns to scrolling; Pan and Rotate stay on until chosen again.
  Desktop screens keep the hover toolbar and drag by default.
- **A hidden legend group is struck through.** Clicking a group in a legend
  greyed it a little; it now also gets a line through its name and count, and
  its dot becomes a ring in the group's own colour. The same on the summary
  charts' legends, on every screen.
- **On a phone the plots sit two to a row, so Enlarge means something.** In a
  workspace narrower than 560 px panels may be as small as 130 px and Auto
  puts two in a row, an overview of every panel at a glance. Enlarge gives one
  the full width and a near-square plot, the others become thumbnails, and
  Restore brings them back; before, a single column made Enlarge change only
  the height. On a small screen Enlarge and Restore are icons, and the Tools
  button and its panel are smaller still (28 px buttons, a 160 px panel), the floating Tools button lines up
  with Enlarge, and the axis titles of a small plot are shortened to fit
  instead of running into each other.
- **Pages fit a phone.** The active-cohort bar no longer runs its count over
  the chips (the count was squeezed to a few pixels) and wraps instead; the
  menu button steps aside while the page is scrolled down and comes back on the
  way up, instead of covering the content; two single-choice fields share a row
  in the toolbars (Projection and Colour by, Method and Grouping variable, ...),
  so the plot starts higher; a chart's legend starts under its export buttons;
  the composition card's collapse button stays on its title row; and an odd last
  figure on Data info fills its row.

# CerebroNexus 8.5.12

- **The PBMC example data can be rebuilt from the raw 10x files.**
  `example.crb` and `demo_full_tcr_bcr.crb` were made by a script that was never
  committed, so neither could be reproduced, and the receptors of the full demo
  were drawn at random from a different donor (`vdj_v1_hs_pbmc3`). The example
  now comes from the one 10x dataset `sc5p_v2_hs_PBMC_10k`, whose TCR and BCR
  libraries were sequenced from the same cells as the gene expression: every
  cell carries its own receptor. `data-raw/build_pbmc10k_example.R` builds the
  full-size `example.crb` from the three raw files, with every threshold and
  seed written in the script and stored in `parameters$build_pbmc10k`. Cells
  whose cell type differs from the rest of their cluster (B cells inside the
  monocyte cluster, for example) are dropped as likely doublets. The cells
  differ from those of the earlier files, whose selection was not recorded. The
  donor is one healthy person, so clones are almost all singletons and the
  clonal-expansion plots show little expansion. The data set opens coloured by
  cell type instead of Seurat cluster, and its marker genes, Enrichr pathways
  and gene-set scores are computed per cell type.

- **One PBMC example instead of two.** With both files built from the same
  cells, `demo_full_tcr_bcr.crb` differed from `example.crb` only by its random
  1,000 cells and its B-cell trajectory, so the trajectory now lives in
  `example.crb` and `demo_full_tcr_bcr.crb` is removed (the installed package
  is about 470 KB smaller). The bundled app's "PBMC - Full (T+B)" opens
  `example.crb`. Code that loads `extdata/examples/demo_full_tcr_bcr.crb`
  should load `extdata/examples/example.crb`. The trajectory now starts at the
  most naive B cells: `data-raw/build_trajectory_demo.R` chooses that root and
  stops if pseudotime does not run from naive to memory-like cells, where
  before monocle picked the start and a rebuild could reverse it.

# CerebroNexus 8.5.11

- **`getMarkerGenes()` marks many more cell-surface genes.** The
  `on_cell_surface` column (with `organism = "hg"` or `"mm"`) came from the
  genes annotated to the Gene Ontology term "cell surface" (GO:0009986), which
  misses about half of the common surface markers: CD79A, CD19, CD3E, CD8A,
  FCGR3A, CTLA4, CD274 and others were marked `FALSE`, and C1QA, C1QC and MBP
  `TRUE`. The lists now come from UniProt: genes whose reviewed protein is in
  the cell membrane or has an extracellular domain, and crosses the membrane
  or is GPI-anchored. UniProt annotates mouse proteins less fully, so the
  mouse list also gets the mouse orthologs of the human list, from the
  human-mouse ortholog table of MGI (The Jackson Laboratory), except those
  whose own UniProt entry places them outside the membrane (e.g. the secreted
  Psg22). Of 173 common human surface markers, 170 are now marked (before:
  94), and of 422 human CD molecules and immune receptors 398 (before: 182);
  mouse is similar. The lists grow from 683 to 3,461 human and from 668 to
  3,946 mouse genes and still ship with the package
  (`data-raw/build_cell_surface_genes.R`).
  Existing data keep their column until their marker genes are computed again.

# CerebroNexus 8.5.10

- **`getMarkerGenes()` marks cell-surface genes again, without internet
  access.** With `organism = "hg"` or `"mm"` it asked Ensembl BioMart for the
  genes of the Gene Ontology term "cell surface" (GO:0009986) on every call.
  Ensembl retired BioMart on its main site in 2026, and the address now
  redirects to an archive that often does not answer, so each call (and each
  Builder build of human or mouse data) waited through three timeouts and the
  `on_cell_surface` column was left out of the marker tables. The two lists
  (683 human, 668 mouse genes) now ship with the package, taken once from
  Ensembl release 115 by `data-raw/build_cell_surface_genes.R`. `biomaRt` is no
  longer a suggested package.

# CerebroNexus 8.5.9

- **`getEnrichedPathways()` queries current Enrichr libraries by default.** The
  defaults were GO 2018, KEGG, WikiPathways, Reactome and Panther 2016;
  Enrichr no longer lists the 2018 GO libraries or Reactome 2016. They are now
  `GO_Biological_Process_2026`, `GO_Cellular_Component_2026`,
  `GO_Molecular_Function_2026`, `KEGG_2026`, `Reactome_Pathways_2024`,
  `WikiPathways_2024_Human` and `MSigDB_Hallmark_2020`, plus
  `Human_Gene_Atlas` and `Mouse_Gene_Atlas` as before. Panther has no newer
  library and is dropped. For mouse data, pass `WikiPathways_2024_Mouse` in
  `databases`. The old libraries can still be passed by name.

# CerebroNexus 8.5.8

- **An exported App without CerebroNexus installed draws a Group with more
  than 40 levels.** Since 8.5.4 the Viewer got the colours past its 40 from
  the package's palette generator, so in an App where the package is not
  installed (an App exported by `createShinyApp()`, or `inst/` copied to a
  Shiny Server) every page that colours such a Group stopped with "there is
  no package called 'CerebroNexus'". The generator, the number of threads a
  CRB is read on and the point size suggested for a spatial section are now
  defined once in `inst/viewer/core/runtime_shared.R`, which the package and
  the Viewer both load, so such an App also reads Viewer Packs on several
  threads and sizes the points of a section without a Pack as the package
  does.

# CerebroNexus 8.5.7

- **The Builder opens large h5ad files without loading their matrices.** A file
  of at least 1 GiB (`options(cerebro.builder.h5ad_metadata_only_bytes)`) is
  inspected from its metadata, embeddings and per-cell totals, read block by
  block. The Allen MERFISH atlas (4.3 million cells) is opened with 5.9 GB
  instead of 28.2 GB. Genes that descend inside every cell, as a 10x file
  lists them, are no longer taken for genes named twice: the 1.3 million
  mouse brain cells (2.6 billion values) open in 4 minutes instead of 27.
- **Large h5ad files are built without holding their matrix.** With the H5
  backend, no analyses and no spatial data, the expression file is written
  from the h5ad block by block; the CRB is the same as from a full read. A
  COVID-19 atlas of 1.46 million cells and 2.3 billion values, too large to
  read at all before, is imported in 8.5 minutes and built in 8.7 minutes
  with 5.7 GB. Other Builds read the file in full first. The genes are
  collected in ranges of 2^26 values (`cerebro.h5ad_stream_budget`, 2^28
  before), so the file is being written sooner and a worker process holds
  less: the Allen MERFISH matrix (613 million values) is written about 30 s
  sooner.
- **A file of more than 2^31 - 1 values says what it needs, before the Build.**
  Such an h5ad file opens, but only the streamed Build can read it. When the
  settings ask for more (the embedded backend, analyses, spatial or Trekker
  data), the Review step names what to change, and a Build that gets that far
  refuses before it reads the file, instead of failing at the end with a
  dgCMatrix error. A full read of such a matrix stops on its last column
  pointer, not after loading its values (18 GB for 2.3 billion values).
- **The Builder starts about 5 s sooner**: its server code is byte-compiled
  when the package is installed.
- A SingleCellExperiment saved as .rds or .qs2 is no longer reused as its own
  snapshot, which could fail to reopen.

# CerebroNexus 8.5.6

- **Faster Builder on large and multi-section datasets.** Switching sections
  in the alignment workbench no longer recomputes all sections (59 sections,
  4.3 million cells: 1.06 s per switch before); the spatial profile matches
  metadata once across sections and counts each section's barcodes with one
  lookup; metadata levels are counted without building a factor first.
- **Changing colours no longer rebuilds a CRB** of a dataset without Trekker
  data within a Builder session; a reused Project artifact refreshes all its
  colour fields.
- **Faster staging and saving.** External images that were already checked
  are not decoded again (44 EAE images: 2.5 s to 0.4 s), a Project save no
  longer walks an unchanged backup manifest and checks its records faster
  (200 datasets: 8.0 s to 4.9 s), and a Build reuses the export's full Viewer
  Pack check together with its cached CRB checksum (about 3 s per GB of CRB).
- **CRBs are written on up to eight threads**, and both CRB and Viewer Pack
  writes share the one-thread fallback when qs2 is built without TBB.
- **The colour picker and alignment legend render faster** with many groups,
  and whole counts are no longer shown as "1e+05".
- **Faster release verification.** Checking a release directory fingerprints
  its entries in one batch while keeping the same safety checks.

# CerebroNexus 8.5.5

- **An exported App without CerebroNexus installed reads the sidecar files of a
  thin CRB.** The readers of the immune repertoire and spatial sidecars lived
  in the package namespace, which a standalone exported App does not have. They
  are now defined once in `inst/viewer/core/crb_contract.R`, which the package
  and the exported App both load, so both read a sidecar the same way (same
  existence and MD5 check, same cell-index check).

# CerebroNexus 8.5.4

- **Choose the group colours in the Builder.** Group colors has a Palette
  select for the dataset, so group colors can match the figures of a
  manuscript: From the data set, Cerebro default, Many distinct colours,
  Seurat / ggplot2 default and Okabe-Ito (colour-vision friendly), the same
  short list for every Group. A color picked by hand keeps its value when the
  palette changes; "Undo picked colours" drops the ones picked for the Group
  on show and leaves the palette as it is (it is greyed out while there are
  none).
- **The Builder starts from the colours a data set brings.** The Group colours
  stored in a Seurat object (`@misc$group_colors`), a SingleCellExperiment
  (`metadata()$group_colors`) or an h5ad file (`uns[<column>_colors]`) used to
  be replaced by the Builder's own colours in the App it built. "From the data
  set" now takes them and is the default when there are some; a level without a
  colour gets a generated one, kept apart from the colours the data set
  brought.
- **Palettes are extended, not stretched, past their colours, in the Viewer
  and the Builder.** A Group with more levels than a palette has colours used
  to get in-between shades from `colorRampPalette()`, which neighbouring levels
  could not be told apart by (closest pair under 1 in CIELAB at 338 levels),
  and every level's colour moved when a level was added. A palette now keeps
  its own colours, and each further level gets the colour farthest from all the
  chosen ones in CIELAB (closest pair about 11 at 338 levels). In the Viewer
  this changes only the levels past the 40th of a Group without colours of its
  own. "Many distinct colours" starts from `pals::cols25()` (25 colours, MIT).
  Past 2,000 levels the colours repeat in a cycle instead of being searched
  for (more colours do not help the eye there, and the first draw of such a
  Group took over a second).
- **The Builder's default colours are the Viewer's.** "Cerebro default" was a
  separate set of 20 low-saturation colours, so an App built by the Builder
  drew a Group in different colours than the Viewer does for a data set
  without them. It is now the Viewer's own default (Flat UI Colors, Dutch then
  Spanish, 40 colours). Apps that were built before keep their colours; a
  project built again gets the new ones unless its colours were set by hand.

# CerebroNexus 8.5.3

- **The Builder no longer stops with "nthreads > 1 requires TBB".** A CRB is
  read on up to eight threads, but a qs2 built without TBB only reads on one,
  so the Builder could not reopen the CRB it had just staged. The read now
  repeats on one thread after that error (and remembers it for the session);
  other read errors are reported as before. qs2 0.1.6 and later only warn
  about the missing TBB; that warning no longer appears on every CRB read.

# CerebroNexus 8.5.2

- **Faster Viewer Pack builds and opens (#294).** A Viewer Pack now stores a
  content digest for each section and item and the package version that built
  it, so a rebuild (`buildViewerPack(overwrite = TRUE)`) keeps the files of the
  items that did not change instead of writing them again. `buildViewerPack()`
  shares the Viewer's on-disk cache of CRB checksums, cell names are hashed in
  memory when possible, and Pack files are read and written with several
  threads. A pack written by another package version is built anew, which also
  gives older packs the point size of each spatial section (format revision 3).

# CerebroNexus 8.5.1

- **Faster page loads and tables (#293).** The Viewer defers its remaining
  scripts and mounts result tables lazily, flushes tables in the first
  round trip and builds the colour ramps of `prettifyTable()` in one
  vectorised step, with cut points to 15 significant digits as
  `DT::styleInterval()` has them. Gene expression no longer debounces twice
  and reads the mean of several H5 genes without a dense row per gene.
  Hidden pages stop leaking outputs across tabs, `fill_height` batches its
  DOM reads, and subsetting and copying of projection tables avoid needless
  copies. Moran's I, ROI rotation and group hulls are defined once per
  process.
- **Sessions on one file share what they compute.** The sorted gene list,
  a section's ROI scope, the trajectory's cells and the clonal UMAP points
  are kept once per R process for each data set file (path, size and
  modification time), so a second visitor on the same file gets them
  without computing them again. Each kind holds a few entries, and all are
  dropped when the last session ends.
- **Options for large data.** `cerebro.crb_cache_slots`,
  `cerebro.idle_initial_delay`, `cerebro.idle_delay` and
  `cerebro.dev_reload` are described in the large-data article.

# CerebroNexus 8.5.0

- **Spatial shows all sections side by side.** A data set with several spatial
  entries (tissue sections, FOVs, capture areas) opens Spatial as a grid with
  one panel per section; the Builder's *Open Spatial with* chooses the first
  section instead. *Sections* takes one section or several, with *All* and
  *One*; *Columns* fixes the number of columns; *Sync zoom* moves the panels
  together; *Embedding* adds a UMAP whose selection highlights the cells in
  every section; *Panel shape* is *Fit tissue* or *Square*. All sections share
  their colours and one colour scale for a gene, RGB co-expression works in
  the grid, and a panel's title shows only its section. ROIs and region
  outlines stay single-section views.
- **The grid chooses each section's picture.** *Background images* lists the
  pictures grouped by section; every section starts with its first picture, a
  chosen picture is a removable chip, *All* gives every section its first
  picture and *None* takes them all away, and a section keeps its choice while
  other sections come and go. Linked views has the same field in its toolbar,
  in place of the *Background images* switch, when its sections have pictures.
- **Spatial aligns its pictures like Linked views.** *Background image* in the
  Spatial settings is the editor Linked views has, one piece of code for both:
  *Adjust background* picks the section on screen (one per panel in a grid or
  ROI view), each section keeps its own opacity, position, scale, rotation and
  flips, and moving a slider redraws the picture at once, with no round trip
  to R. *Copy alignment as preset* writes the `spatial_image_settings` code
  for the section chosen.
- **Points over a dark picture get a light outline.** Over a picture darker
  than a mean brightness of 0.35 (a fluorescence image such as the Kukanja
  DAPI sections) points are drawn with a light outline. It is on by default;
  *Outline points on dark pictures* in the settings of Spatial and Linked
  views, and in the Builder's Spatial display settings, turns it off.
- **Points start at size 4, smaller where cells crowd.** The Viewer,
  `launchCerebro()`, `createShinyApp()` and the Builder default to 4. The
  Viewer Pack, written with the CRB (so by the Builder and `saveCerebro()`),
  records for every section the size that suits its cells in a small panel:
  the spacing of the points on screen, from the tissue's area over its number
  of cells, from 1 to 4. The grid and Linked views scale that size with the
  panel they draw it in, so 66,000 cells in a small panel get 1 to 1.5, a
  sparse section keeps 3 to 4, and an enlarged panel grows back. The Viewer
  itself decides nothing about the data: a Pack written before has no size
  (4), and a size an author or a reader sets is used as it is. The fixed rules
  are gone: size 1 above 100,000 cells (and its option
  `large_data_point_size_cells`), and smaller, lighter points in small grid
  panels.
- **Enlarge reads like a photo viewer.** In Linked views, the Spatial grid and
  Gene expression's separate panels, Enlarge shows one panel large and the
  others as a strip of thumbnails beside or below it, scrolled by its arrows
  or the arrow keys; a click on a thumbnail enlarges it. Enlarge and Restore
  move each panel smoothly, and thumbnails off the strip are drawn only when
  the strip shows them (on the 59 Allen sections Enlarge stalls the page for
  about 60 ms instead of 130 to 180 ms).
- **Every page lays out and names things the same way.** Panels are at least
  250 pixels a side and the page scrolls below that; Linked views has a
  *Columns* field and fills the window; toolbars pack tighter; fields read in
  one order (data, *Display mode* or *Colour by*, genes, options) with the same
  names (*Panel shape*, *Sections*, *Gene*); a multi-select shows its first
  item and a count such as "12+"; the composition plots pick *Plot type* and
  *Bars show* in fields; *Square* keeps the panel's canvas.
- **Sliders and Preferences.** Point size, opacity and % of cells reach every
  panel of Linked views once the reader moves a slider, and dragging them no
  longer stalls. *Highest expression on top* is in the sidebar's Preferences,
  the same setting as in Gene expression's settings, and is on by default.
- **A grid of many sections opens in seconds.** On the Allen atlas (3.9
  million cells in 59 sections; Windows, Chrome) every section is drawn after
  about 3 s instead of 31 s: the sections arrive in batches and draw as they
  come, their positions are read from the Viewer Pack, recolouring updates the
  panels in place (a gene few cells express sends those cells only), and a
  panel keeps its maps over its own cells, so a tab of its own with all 59
  sections holds 0.75 GB of JavaScript heap instead of 1.9 to 2.1 GB. A grid
  of many sections shows a turning ring while it loads.
  Without WebGPU (no adapter, Firefox, Safari) the panels take turns at the
  page's WebGL2 contexts, which Chrome limits to about 16: the panels near the
  window hold them, a lost one is made again, and a grid of 59 sections no
  longer falls back to Canvas2D (0 of the 12 panels in sight on the GPU and
  43 contexts lost before, 12 of 12 and none lost now; longest stall 0.7 s
  instead of 1.7 to 1.9 s). A browser with no GPU behind WebGPU or WebGL
  (software rendering, or Canvas only) draws every point on the CPU, so
  Spatial and Linked views show 2 panels at a time there, with the Columns
  field fixed at 2; the *Show all panels* preference lifts it.
- **Linked views and gene colouring are faster on large data.** Linked views
  builds the sections of a data set without ROIs from the Viewer Pack's rows
  and makes cell names only for the cells that need them, and draws its
  sections first: opened by its tab after loading, it is ready after about 1.6 s
  instead of 5 to 10 s on the Allen atlas (the Viewer builds its sections while
  idle after loading), and a tab of its own with all 59 sections holds 0.45 GB
  of JavaScript heap instead of 5.2 GB. With WebGPU the
  GPU draws a gene's points through the paint order (1.2 s instead of 2.4 s on
  the first gene of Gene expression, 0.65 s instead of 1.05 s on the next), the order is found by a radix sort, Moran's I
  finds neighbours through buckets (1.6 ms a section instead of 26 ms), and
  Colour management writes its pickers at once (1.0 to 1.8 s instead of 3.5 to
  4.1 s with 1,640 groups).
- **Background pictures cost less.** A picture that arrives redraws only its
  own panels, Linked views fetches pictures kept in files over HTTP instead of
  as base64 through the websocket (the 52 Kukanja EAE pictures: 0.13 s of
  script instead of 1.7 s of long frames), and the Viewer keeps decoded
  pictures, so returning to a data set shows them with its cells.
- **The Builder stores Spatial images and layout.** The Spatial alignment panel
  stores images as files beside the Viewer App (a smaller CRB, the default) or
  inside the CRB; the Viewer display settings choose how Spatial opens and
  whether points get the dark-picture outline. A CRB stores each section's
  expression as a reference to the object's matrix instead of a second copy
  (the Visium demos' CRBs are half as large and read in a quarter to a third
  of the time); CRBs written before read as before.
- **Demo data sets with many sections.** `Rscript run-demo.R
  --data=allen,eae,ms` prepares the Allen MERFISH atlas (59 sections, 3.9
  million cells) and the Kukanja et al. 2024 spinal cord data (EAE, 44
  sections; MS, 6), the last two with the authors' DAPI picture of every
  section, aligned to the cells. `--data=dlpfc,mouse_brain,breast,prostate`
  prepares four public Visium data sets with their H&E pictures for the
  Builder. Sources and licences are in `data-raw/large-demo/`.
- **Fixes.** A data set with a group of a thousand levels or more (the Allen
  atlas's 1,201 supertypes) no longer ends the session when it opens; a
  colouring by more than 24 groups shows three rows of its legend and a *Show
  all* button.
- **Dense sections on a dark picture.** The light outline of the points no
  longer whitens a section of a hundred thousand cells (the Xenium MS demo):
  it fades in with the point size, and in the WebGPU and WebGL2 renderers it
  fades with the point opacity, as the Canvas one does. The EAE demo leaves
  out the 8 brain sections of the authors' file and keeps the 44 spinal cord
  sections.

# CerebroNexus 8.4.12

- **Restructured guides (#267).** The documentation starts with a new
  "Getting started" vignette, `vignette("import_your_analysis")`, which
  leads with the workflow, the Builder and a runnable example. It replaces
  the `use_sce_and_anndata_data` vignette, so
  `vignette("use_sce_and_anndata_data")` no longer exists. The Seurat
  workflow vignette moves to How-to, focuses on what CerebroNexus adds and
  runs again on Seurat v5 (`VariableFeatures()`, `LayerData()`,
  `layer = 'data'`, `celldex::BlueprintEncodeData()`). On the website,
  overlapping articles are merged: the three table guides into "Tables and
  plots", the app-sharing guides into "Create a self-contained Shiny app",
  and the H5 guide into the large-data guide; the old article addresses
  redirect to the new ones.

# CerebroNexus 8.4.11

- **HLA & TCR Motifs no longer stays on "Still loading" when it opens on
  another sub-tab than Motif Network** (#270). The page waited for its motif
  network canvas to paint, which never happens while Data & QC, Network data
  or HLA Associations is showing. A canvas page now waits for its canvas only
  while that canvas is on the visible sub-tab; otherwise it finishes when its
  outputs settle, like the other pages.

# CerebroNexus 8.4.10

- The source-checkout demo launcher accepts `--data=xenium-prime`: the
  optional 10x Xenium Prime 5K fresh-frozen mouse brain, with all panel genes,
  published clusters and UMAP, and a four-stain composite microscopy PNG.
  Expression uses an H5 sidecar; the composite is embedded in the CRB with
  source-derived bounds, so it is aligned without manual offsets. Data stay
  in the user cache (`CEREBRO_LARGE_CACHE`), outside the package/CRAN tarball.
  The microscopy is read with Bio-Formats (`RBioFormats`), which only building
  the demo needs. This uses the existing image renderer; interactive channels
  and tiled microscopy are not added.
- **Split by on the Spatial page draws its cells again for a data set with a
  Viewer Pack.** Once the Pack's cell-name file was ready, a split frame sent
  neither cell names nor the rows that stand for them, so every panel was
  empty (0 of 63,173 cells for the Xenium Prime 5K demo; the smaller Xenium
  demo has no Pack and was not affected). The frame now carries
  the canonical rows and the file, and the browser resolves a range of rows.


# CerebroNexus 8.4.9

- **Numbered groups in natural order (#284).** Group levels such as
  "Cluster 1", "Cluster 2", ..., "Cluster 10" are listed in natural order:
  numbers compare as numbers, decimals included ("res_0.25" before
  "res_0.5"), so legends, colours, filters and choices no longer read
  "Cluster 1, Cluster 10, Cluster 11, ..., Cluster 2". Export
  writes character groups in this order. CRBs written before store plain
  sorted levels; the Viewer puts those in natural order once when it reads
  the file (about 10 ms for two reordered groups on 1.3 million cells), so
  they need not be rebuilt. A factor whose levels were chosen in another
  order, and an ordered factor, keep their order; a trailing "N/A" stays
  last. Since colours follow the level order, a reordered group of such a
  CRB gets different colours from "Cluster 2" on (for example, "Cluster 10"
  no longer takes the second colour).
- **Split-by panels in level order.** Spatial "Split by" panels follow the
  column's levels (natural order for text), with missing values last,
  instead of the order in which their first cells occur. A saved ROI order
  still comes first.


# CerebroNexus 8.4.8

- **A short wait shows no progress card.** A progress notification of the
  Viewer (a gene, a spatial section, a result table) appears only once its
  work has taken 400 ms, and goes the moment the work is done instead of
  fading out over 250 ms with its spinner still turning. Choosing another
  table on Enriched pathways (example data set; Windows, Chrome on the GPU,
  medians of 7 alternating rounds) leaves the screen still after 7 ms instead
  of 291 ms. A single result that is updating (dimmed, "Updating this
  result") and the spinner card over a plot wait the same 400 ms, where they
  came after 120 ms and at once, and so does the spinner of a result area that
  is still empty, so a result ready sooner is not even dimmed.
- **The Abundance tab of Immune repertoire opens at once.** Its clone-size
  histogram (0.2 s for 1.46 million cells) is counted shortly after the page
  has drawn, and kept, instead of when the tab is opened: the tab is drawn
  after 207 ms instead of 289 ms (Ren atlas; medians of 7 alternating rounds).
- **A single change to a projection is drawn at once.** Projection, Gene
  expression, Spatial and Trajectory gathered every change for 150 to 200 ms
  before drawing it, even a lone choice such as another colour column. A
  change after a quiet spell at least that long is now applied at once; a
  burst of changes (a slider being dragged) is still gathered, and its last
  value always lands. Colouring the Projection of 1.3 million cells by
  another column is drawn after 7 ms instead of 193 ms (medians of 7
  alternating rounds).
- **The table of selected cells and the HLA hints work from the keyboard.**
  The column headers of the table sort on Enter or Space and say how they are
  sorted, the menu buttons say whether their menu is open, and Escape closes a
  menu. The info marker beside an HLA control can take the focus, shows its
  hint then, and a screen reader reads it. Text of the data set placed in the
  Viewer's pages now has its single quotes escaped as well.

# CerebroNexus 8.4.7

- H5-backed data sets no longer falsely report mismatched cell names when
  exported and opened with different `rlang` versions. New thin CRBs use
  schema 5 with an explicitly versioned XXH3-128 checksum of the ordered
  UTF-8 names, separated by zero bytes. The optional `digest` accelerator
  encodes and hashes raw bytes in native code without R-object serialization,
  decimal prefix allocation or temporary files.
  Byte writes explicitly disable native-encoding translation, so non-ASCII
  names produce the same checksum in UTF-8 and C/ASCII locales.
  `digest` remains optional in Suggests; without a supported version, the
  existing file hasher checks a temporary file of the same bytes with the
  same checksum. No new required Imports are added.
  Ordinary readers now require schema 5 and reject schema-3/4 files immediately
  with a `convertCerebro()` message, without historical-hash retries on app
  restart. The explicit converter verifies either historical `rlang` checksum
  once and rewrites the CRB while reusing its existing H5 matrix. Reordered or
  foreign cells remain rejected.
- **Migration required for older thin H5 CRBs, regardless of dataset size.**
  Stop apps using the export and run `convertCerebro("dataset.crb")` once
  with the updated package before deploying the updated Viewer. Rebuild any
  Viewer Pack if conversion did not already rebuild it. Embedded-expression
  CRBs are unaffected. New schema-5 exports require an updated reader.
- Normal ordered-cell checks still run before expression access in a new app
  process and are cached for that process/file version; conversion does not
  disable integrity checks. Cell-name validation errors are caught at the
  shared Viewer sidecar boundary, including gene summaries, Spatial, Linked
  views and Trekker, without disconnecting Shiny or painting replacement values.

# CerebroNexus 8.4.6

- **The large demo data sets keep one folder, and know what made them.** The
  scripts in `data-raw/large-demo/` put a prepared data set in
  `<name>/prepared/` instead of `<name>/cerebro-v<number>/`, and its stamp
  (`demo-version`) records the CerebroNexus version and a hash of the script's
  functions instead of a number that had to be raised by hand. A run prepares
  the data set again when either changes; before, a data set made with older
  defaults (the uncompressed H5 file of the Ren atlas, 27 GB) was taken as
  current until someone remembered the number. Folders `cerebro-v2` and
  `cerebro-v3` are no longer read.
- **More than 200,000 cells go to an H5 file by default.** The export and
  convert functions (`exportFromSeurat()`, `exportFromSCE()`,
  `convertSeuratToCerebro()`, `convertSCEToCerebro()`,
  `convertH5adToCerebro()`) take `expression_matrix_mode = "auto"` by default:
  `"h5"` for more than 200,000 cells, `"embedded"` up to that (the option
  `cerebro.h5_cell_threshold` sets the number). A matrix kept inside the CRB is
  read whole into memory at every start of the Viewer; from the H5 file the
  Viewer reads only the genes it shows. `"embedded"` and `"h5"` do what they did.
  An H5 file needs the CRB's name to end in `.crb` and the HDF5Array package;
  when `"auto"` chose it and either is missing, the error says so.
- **An h5ad with more than 2^31 - 1 non-zero values converts on the h5 route.**
  A dgCMatrix cannot hold that many values, so `convertH5adToCerebro(
  expression_matrix_mode = "h5")` used to stop on the full 1.3 million cells
  of the E18 mouse brain (2.6 billion values). Such a matrix (an HDF5 CSR `X`)
  is now not read into R, and the file is read once for both the per-group
  summaries and the gene-major expression file: each block of cells is sorted
  by gene, adds its share to the summaries, and is left in a scratch file next
  to the result (compressed with zstd where R has it, its values in 4 bytes
  when the h5ad stores 32-bit floats), and each range of genes is then
  collected in memory from those (`cerebro.h5ad_stream_budget`, default 2^28
  values per process, about 5 GiB), in several R processes
  (`cerebro.h5ad_stream_workers`, at most 4 by default: 8 ran out of memory on
  a 128 GB machine). The main process appends each range as soon as it is in,
  while the processes go on with the next ones. The file holds what the plain
  route writes; values the h5ad stores as 32-bit floats stay 32-bit floats in
  it (they read back as the same doubles), which halves what the one R thread
  that writes the file compresses, and makes it 8 % smaller. On the 1.3 million cells of the E18 mouse brain the writer
  takes 283 to 301 s with 4 processes; reading the whole file again for every
  range of genes, as it first did, took 705 s, and appending a wave of ranges
  while the processes waited, 319 to 331 s. The whole conversion of the 21 GB
  h5ad of those cells takes 451 s; with its values written as 64-bit floats it
  took 524 s, and reading the file once more for the summaries first, 766 s.
  A cell and gene named twice in a row (valid in CSR) are added up, as the
  ordinary reader does.
  The embedded mode and the other sources still need a matrix that fits.
  The demo-data scripts in `data-raw/large-demo/` (mouse brain, Ren) write
  their H5 file with this writer too; their own transposing helper
  `h5_transposed_write.R` and its test are gone, and so is the level-3
  "[compressed]" twin of each demo's H5 file (`h5_compressed_variant.R`): the
  demos' H5 files are written at gzip level 1. So is the file `exportToH5ad()`
  writes (it used level 4).
- **The first gene of a large H5 file no longer waits for the checksum.** The
  checksum of the H5 file is still computed in the background, once per file
  (the result is kept in the user cache), but a read of a gene's row does not
  wait for it any more: every read looks again, and the first one after the
  check is done refuses the file if it does not match the CRB. Attaching the
  whole matrix (`getExpressionMatrix()` and the other accessors that do not read
  a single row) still waits for the check, so that a file that does not match
  is never handed out. Before, the first gene of a process that opened an
  unverified 11 GB file waited 47 s for the check.
- **The H5 file is compressed by default again, at gzip level 1.**
  `exportFromSeurat()` and `convertSeuratToCerebro()` write the H5 expression
  file at gzip level 1 (`h5_compression_level = 1`), and so do the SCE and
  h5ad routes (which used HDF5Array's level 6). On 500,000 mouse brain cells
  (1.0 billion values) level 1 gives a file within 3 % of level 6 (4.06 and
  3.95 GiB, against 11.4 GiB without compression) and writes it in 222 s
  instead of 361 s. The compressed file keeps its checksum, copy and
  file-cache cost several times below that of an uncompressed one.
  `h5_compression_level = 0` keeps the uncompressed file.

# CerebroNexus 8.4.5

- **Local open-mode Viewers require a per-run access token.**
  `launchCerebro()` automatically opens and prints an authorized URL when
  the effective bind address is loopback. Shiny sessions reject missing or
  incorrect tokens before any Viewer server code runs. `require_token = TRUE` forces
  protection on any address; `FALSE` explicitly opts out, for example behind
  an authenticated reverse proxy. `cerebroStart()` and `start.R` support the
  same setting (`--require-token=auto|true|false`). The generic HTML interface
  stays public and keeps its original cached-page and early-start shortcuts;
  without the token it cannot start a working session or accept uploads.
  Data-bearing plot previews use private per-run URLs, published once the
  token is available, while datasets load. Tokens are supplied automatically
  in the browser URL; no password entry or secret HTML filename is needed.
  Closed-mode and generated standalone Viewers keep their existing defaults.
  Opening a bare Run App URL without the token shows an explanation pointing
  to the authorized link in the R console. This is local access hardening,
  not a replacement for HTTPS and deployment authentication.
- **Breaking change for loopback-backed proxies serving an open-mode Viewer.**
  An open-mode `launchCerebro()` / `cerebroStart()` behind nginx, Shiny Server,
  or a Docker loopback mapping can also bind to localhost, so the automatic
  token rule applies there too. For an intentionally public deployment, or
  one already protected by proxy authentication and HTTPS, explicitly set
  `require_token = FALSE` (`--require-token=false` with `start.R`).
  The bind address alone does not distinguish a personal Viewer from a
  proxy-backed deployment; untrusted proxy headers do not disable protection.

# CerebroNexus 8.4.4

- **The Builder needs an access token.** `launchCerebroBuilder()` now
  makes a random token for each run and opens the page at an address that
  carries it (`?token=...`, also printed in the R console). Without the token
  the page is refused and no session starts. Shiny checks neither the
  Origin nor the Host of a connection, so before this a web page open in the
  same browser (through a cross-site WebSocket or DNS rebinding), or another
  user of a shared machine, could connect to the Builder's port and drive it:
  browse the home folder, open files and run the code inside an `.rds`.

# CerebroNexus 8.4.3

- **CI formatting uses the latest official Air binary.** The formatting workflow
  downloads the latest published release with `posit-dev/setup-air`, instead of
  installing Air through Nix. This avoids Nix packaging failures and compiling
  the formatter from source. R tests, package checks and pkgdown continue to use
  their existing environments.

# CerebroNexus 8.4.2

- **A rotated, flipped background image is no longer mirrored against its
  cells.** In `spatial_image_settings`, `offset_x`/`offset_y`, `scale_x`/
  `scale_y` and `flip_x`/`flip_y` now act in the image's own unrotated frame,
  and `rotation` is applied last, about the coordinate origin, as
  `spatial_plot_rotation` rotates the cells. Settings found for the unrotated
  section therefore stay aligned when the same `rotation` is added to the image
  and to the plot. Before, flips and offsets were read after the rotation, so
  `flip_y` acted as `flip_x` at 90 degrees. Settings with a rotation and no
  offset, flip or uneven scale (such as the MERFISH demo) draw as before;
  hand-written settings that combine a rotation with them need re-checking.
  The Builder writes settings in the new form. Linked views files are now
  saved as version 2; a version-1 file is converted on import, so its
  backgrounds open where they were saved. A version-1 background with an
  uneven scale at an angle that is not a multiple of 90 degrees (drawn sheared
  before) has no equivalent, and such a file is refused with a message.
- **The bundled demo data sets draw their cells at size 5 and full opacity.**
  The app gave HLA & TCR points of size 1 at opacity 0.3, so its 2,000 cells
  of one cell type (light yellow) were close to invisible on the Projection
  page. All demos in `inst/app.R` (PBMC was at size 6, Trekker at 4.4 and
  opacity 0.85) now start at the defaults of `launchCerebro()`; the settings
  drawer still changes them. The large demos of about a million cells keep
  their small points (size 1).

# CerebroNexus 8.4.1

- **Closed Viewers also block HLA typing uploads.** The Data & QC tab hides
  session-override controls, and the server rejects HLA uploads and
  clear-override events unless the Viewer is explicitly in open mode.
  Stored HLA typing, analyses and downloads remain available, as do
  view-configuration JSON imports. Coverage uses the full row in closed mode,
  without an empty upload panel. When stored typing is absent, closed-mode
  messages explain the limitation without suggesting an unavailable upload.

# CerebroNexus 8.4.0

- **The Projection is prepared while Data info is read.** Data info stays the
  start page, and a click on Projection no longer waits for the session to
  build the plot: as soon as the data set is read and Data info sent, the
  session sends the Projection's first frame, which the browser keeps and
  draws when the page is first shown. The browser has also fetched the Viewer
  Pack files of the plot's preview by then, and draws that preview at once if
  the click comes before the frame. With 1.3 million cells (WSL, software
  WebGL, medians of 5), a click 10 s after Data info appeared shows the plot
  in 0.49 s (8.3.5: 0.74 s), and a click before the data set is read shows
  the preview after 0.08 s. `initial_page` in `createShinyApp()` still
  chooses another start page (`"projection"` opens on the plot, with its
  preview while the session starts).
- **The other pages are prepared while the first one is read.** Once a
  session has had no input for three seconds, it loads the code of the pages
  its data set has, sorts the gene list the gene selectors share, reads the
  gene ID table and checks the Viewer Pack files, one task at a time, and
  stops at the next click. With 1.3 million cells, opened after 15 s on the
  Projection: Gene expression 0.43 s instead of 0.58 s, Gene ID conversion
  0.33 s instead of 0.44 s, Trajectory 0.53 s instead of 0.64 s, Linked views
  0.59 s instead of 0.65 s, Groups 0.23 s instead of 0.28 s. Opened after 4 s,
  they open as before. The HLA & TCR motifs page, which computes from the
  repertoire as soon as it is loaded, waits for its visit as before. The gene
  ID table is also read once per process instead of at every render of its
  page.
- **Immune repertoire opens sooner.** With a Viewer Pack that has the
  repertoire encoded, the page is prepared like the others while the first one
  is read, its encoding is read from the Pack then, and the first loading
  spinner of the process is built: 0.33 s instead of 0.45 s for the 1.46
  million cells of Ren. With a Pack built before that encoding, the encoding
  the page made in memory is kept between sessions in two files, the clone
  names apart: they are read only by the clone tables and Compare, so a later
  session opens the page in 0.5 s instead of 5.6 s and holds 400 MB less. An
  encoding kept by an earlier release is converted at its next use.
- **A large repertoire is encoded in another R process.** Encoding the
  repertoire of a data set without a current Viewer Pack (Ren: 25 s) held the
  App's R process, so every page of every session waited for it. Another
  process encodes it now and keeps it in the user cache; the Immune
  repertoire page says it waits and fills in when it is done, and the other
  pages open as before meanwhile (Groups 0.3 s instead of 20 s). A small
  repertoire (under 50,000 rows) is still encoded at once.
- **Immune repertoire draws its map at once while the repertoire is encoded.**
  With a Viewer Pack built before the encoding, the page waited for all of it:
  Ren drew its Clonal projection 26 s after the click. The map is now drawn
  from the Pack's index of each receptor's cells, which gives the same cells,
  clones and clone sizes, while the other process encodes the rest for the
  other tabs: 1.1 to 1.5 s after the click. That process now starts while the
  first page is read, instead of at the visit, and with a larger first heap
  (most of its time went to garbage collection): 19 s instead of 27 s for
  Ren. A thin CRB's repertoire is matched to its cells by their row, without
  reading the cell names. The notice that the repertoire is being encoded is
  shown on the Immune repertoire page only.
- **Linked views opens 0.1 s sooner.** The workspace came in two parts: one
  projection first, drawn and painted although it stays hidden until the rest
  is there, and only then the request for the rest, after which everything was
  built and drawn again. The rest is now requested as soon as the first part's
  data is in, and the workspace is drawn once (if the rest is late, the first
  part is drawn alone after 1.5 s, as before). Point colours by group or by a
  continuous value are packed once per level or step instead of once per cell
  (the trajectory panel of 1.3 million cells: 50 ms instead of 80 to 95 ms, at
  every recolouring too), a group's cells are counted for the legend once
  instead of at every render, and a slider is no longer rebuilt when its state
  has not changed. With 1.3 million cells, after 15 s on the Projection: 0.57 s
  instead of 0.66 s (WSL, headless Chrome).
- **Colour management opens sooner for groups with many levels.** The page
  makes a colour picker for every level of every group: 661 for Ren, which
  took 2.4 s, most of it in the browser. A picker is now made when it comes
  near the screen (a level without one keeps its colour), and the pickers are
  built without looking up colourpicker's version for each: 0.75 s.
- **A page opened while the App connects no longer stays "Loading".** Since
  the page is on screen before its session starts, a page could be clicked
  while the browser was connecting. Shiny then sent that click ahead of its
  `init` message, which set the server back to Data info, and the Projection
  waited for good (5 of 19 starts of the 1.3 million cell data set with an
  empty cache, 14 of 20 with the page kept). No input is now sent before
  `init`; 31 of 31 starts drew their plot.
- **A Viewer Pack is built 0.7 s sooner.** The CRB was hashed twice, for the
  manifest and for the check of the pack right after; now once. A Build of
  100,000 cells with the matrix in the CRB: 11.3 s instead of 12.1 s.
- **`createShinyApp()` frees what it read before it returns.** It reads each
  CRB whole, and R collected that only when it next ran short, so a second
  export in the same R session read its CRB on top of it. Exporting a 100,000
  cell CRB with its matrix inside twice now peaks at 2.5 GB instead of 3.3 GB.

- **The App starts sooner.** On a first start the page waited for the whole
  preparation, the data sets read included; it is now sent first and its files
  load while R reads the CRB (on the threads `qs2::qopt("nthreads")` allows,
  at most two under R CMD check). The start page is marked in the page itself,
  so a session that starts on the Projection (`initial_page = "projection"`)
  sends its first frame at once, without the browser asking for it. With 1.3
  million cells and that start page the plot is drawn 5.2 s after the R
  process starts instead of 5.9 s with an empty cache, and 4.0 s instead of
  4.2 s with a kept one (measured with four threads). A CRB's checksum, which
  names the data set of its Viewer Pack, is kept between starts; a file
  replaced by another of the same size and modification time is hashed again.
- **Less is sent, and less is computed per cell.** Gene expression recolours
  from 256 colour steps instead of computing every cell's colour, and finds an
  H5 gene's cells from the row it read: one gene 0.59 s instead of 0.68 s,
  twelve genes 0.78 s instead of 0.92 s. "Highest expression on top" sorts the
  cells by their values in buckets, in the same order. Trajectory no longer
  sends an index of its 1.3 million cells the browser already has from the
  Viewer Pack (49 KB instead of 6.9 MB when it opens), Linked views colours by
  a group from the Pack's codes (7 ms instead of 148 ms), Extra material draws
  its table with the page instead of after two round trips (0.29 s instead of
  0.39 s), and HLA & TCR motifs no longer loads igraph and stringdist for its
  first view and is prepared while the first page is read. The result page
  loader shows after 400 ms instead of 180 ms, and not on a page already drawn.
- **Viewer Pack revision 2.** A Pack built again with
  `buildViewerPack(overwrite = TRUE)` holds the default Clonal projection of
  each receptor and the HLA & TCR motifs first frame without its segments
  (older Packs work as before). With it, for the 1.46 million cells of Ren:
  Immune repertoire 0.50 s instead of 0.66 s, with the same pixels, legend and
  hover and 0.2 MB instead of 5.4 MB over the websocket; HLA & TCR motifs 0.21 s
  instead of 0.53 s. The repertoire is encoded in fewer passes: the same
  encoding, 13 s instead of 20 s for Ren. The analysis tabs are built when
  first shown or once the page is quiet, so plotly.js no longer loads with the
  Clonal projection, and they no longer wait for the toolbar controls hidden on
  the Clonal projection: the next tab (Abundance) 0.24 s instead of 0.45 s.
  Abundance, Homeostasis and Isotype are drawn by the Viewer's own charts
  instead of plotly; they have no zoom, pan or box selection, and download as
  SVG or PNG.
- **A page draws its first view without waiting for the browser between
  steps.** Every page gains from three changes:
  - The outputs of a page whose code loads on the click are no longer held
    until the browser reports them visible: the browser reports them with the
    click.
  - Tables and plotly charts load DT and plotly when they first draw, not when
    the page's code loads.
  - The controls a page makes on the server are read, until they reach the
    browser, with the value they will have. A table or plot no longer waits for
    them to make the round trip.

  The packages loaded while a session is quiet are loaded one at a time, after
  the pages, so a click waits for one package at most. Times in a separate run:

  | Page | Before | After |
  |---|---|---|
  | Most expressed genes | 0.60 s | 0.37 s |
  | Marker genes | 0.54 s | 0.41 s |
  | Trajectory | 0.49 s | 0.21 s |
  | Colour management, opened in a tour | 0.25 s | 0.13 s |
- **Spatial finds a section's cells by the Viewer Pack's index** instead of by
  their names, and draws a single unrotated section from the Pack: CosMx 0.62 s
  instead of 0.75 s, with the same pixels.
- **Faster edits in the Builder's Configure page, again.** An edit no longer
  searches the recommendations for references or validates the metadata
  recommendation again when neither changed, builds the Group catalog once
  instead of three times, and does not send the Group detail and the metadata
  preview again when they are unchanged: 18 ms instead of 27 ms in the Shiny
  process for an edit with 64 metadata columns.

Times above: Windows, medians of 4 rounds (12 for the result pages) against commit 05b200515 of this
branch, measured with the paper's standard (`measure_session.R`).

# CerebroNexus 8.3.5

- **Builder from the package sources.** When the Builder runs next to the
  package sources (`CEREBRO_PACKAGE_SOURCE`, or a source folder at `..` or
  `../..`), it reads CRBs with `R/cerebro_io.R` alone. Two of those readers
  called `.isString()`, defined in another file, so making an App stopped
  with "The staged App inputs differ from the frozen plan". The helper now
  lives in `R/cerebro_io.R`, and that message names its cause. Installed use
  was not affected.

# CerebroNexus 8.3.4

- **Sparse expression after `readCerebro()`.** In a fresh session,
  `nrow(crb$expression)` of a CRB with an embedded sparse matrix returned
  `NULL`, because R loads Matrix only during that first call. `readCerebro()`
  now loads Matrix when the file holds such a matrix. 8.3.2 did this for the
  package's own getters only. H5-backed matrices stay unread until first use,
  and the App start is not slowed: it reads data sets with its own reader.

# CerebroNexus 8.3.3

- **No empty projection after switching data sets.** Shiny keeps the last
  value of a group filter after its control is gone, so right after a switch
  the server still read the filters of the previous data set. Their levels do
  not exist in the new one, and the first frame of the Overview, Gene
  expression, Spatial or Trajectory projection had no cells until the filters
  were drawn again. A filter that names a level the group does not have now
  filters nothing.

# CerebroNexus 8.3.2

- **Sparse expression in a fresh session.** The first call on a sparse
  expression matrix read from a `.crb` returned `NULL` or failed, because R
  loads Matrix only during that call: `getGeneNames()`, `getCellNames()` and
  the other expression getters now load Matrix first, as `getSpatialData()`
  does since 8.3.1. In the Viewer the first data set showed no gene count in
  its overview. The App start is as fast as before: Matrix is loaded at the
  same moment.

# CerebroNexus 8.3.1

- **Weekly update of the Nix environment.** `create_env.R` gives rix the list
  of nixpkgs snapshots from GitHub. rix 0.18.5 checks the date against a copy
  of that list bundled at its release, which ends on 2026-08-24, and so
  rejected the date of the newest snapshot in the osmzhlab cache.
- **Spatial expression in a fresh session.** `getSpatialData()` loads Matrix
  when the expression it returns is a sparse matrix. Before, `nrow()` and
  `dim()` of it returned `NULL` until something else had loaded Matrix.

# CerebroNexus 8.3.0

- **Start of an App behind Shiny Server.** An App that Shiny runs from an
  `app.R` (the demo App of the package under Shiny Server, or
  `shiny::runApp()` on its directory) is usually started by its first visitor,
  because Shiny Server stops an App nobody uses. That visitor now has the plot
  3.6 s instead of 7.1 s after the page is requested, and 4.5 s instead of
  8.0 s with 1.46 million cells; the preview of the first view after 1.6 s
  instead of 4.6 s (3.0 s instead of 5.2 s); the first byte of the page after
  1.1 s instead of 3.6 s; and the page takes 17 requests instead of 67 (one
  Shiny Server in Docker, medians of 6 cold starts). `app.R` makes the page
  and starts; plotly, DT, dplyr and the server code are loaded once the page
  is sent, while the browser fetches its files, and the server function is
  compiled to byte code after the first session has its page. From its second
  start on such an App serves the page as a file with its scripts and styles
  joined, as `launchCerebro()` does; under Shiny Server that was never kept,
  because the process refused the request for its own page. The first start
  after an installation, or after a change of Shiny Server's configuration,
  sends the page as before. A visit to a process that already runs is
  unchanged. Apps exported with `createShinyApp()` start as before.

# CerebroNexus 8.2.2

- **New logo.** The hexagon logo is redrawn: the brain sits in the middle with
  its two halves in the colours of the clusters, linked to a UMAP, a spatial
  section and antibodies, over the name. It heads the README and the pkgdown
  site and appears in the Viewer's About tab.

# CerebroNexus 8.2.1

- **Faster edits in the Builder's Configure page.** A change (a Group ticked, a
  default chosen, an analysis switched on) took 0.8 to 0.9 s whatever the size of
  the data set, because the whole data set entry was validated again, several
  times over. The Viewer page catalog is built once, the dataset state of an
  accepted edit is derived once, and the search for references skips what the
  stored entry already has. With 63 metadata columns an edit takes 0.27 to 0.43 s
  in the browser.

# CerebroNexus 8.2.0

- **First view.** A `?page=projection` link shows its plot before the session
  has started: 0.5 s instead of 1.2 s after the page is requested with 10,000
  cells, and 0.6 s with 1.3 million, on one Windows desktop.
  The page draws a preview of the cells with the colours and point size of the
  first frame, and the plot replaces it when it is ready; until then the
  preview does not zoom or select. The preview is taken from a frame the Viewer
  has sent, so the first visit of a data set still opens as before; it is kept
  in the user's cache directory, and the first visitor after the next start
  has it too. An App with a login shows no preview. The page also opens
  directly, without showing Data info first, and the Viewer Pack files of a
  configured data set keep one URL for all sessions, so a browser downloads
  them once. The view of an address comes only from a frame of the data set
  that address opens, not from one the visitor switched to, and not for a link
  that names a data set the App does not have. The preview lays out the legend
  of the groups itself, so its cells are where the plot will draw them and do
  not move when the plot takes over.
- **Start before the data sets.** `launchCerebro()` starts its web server
  before it reads the data sets, so the App answers 0.7 s after the R process
  starts whatever their size: before, after the data sets were read (1.7 s
  with 10,000 cells, and later the larger they are), on one Windows desktop.
  A page requested meanwhile is sent at once, with the preview of its first
  view; it is the HTML document of the previous run, kept in the user's cache
  directory with the page. Its session starts once the data sets are read: a
  browser that asks as soon as the App answers has a page that responds to
  input 1.1 s instead of 2.1 s after the R process starts with 10,000 cells,
  and the plot replaces the preview after 2.0 s instead of 3.3 s. The first
  process of an installation has no document yet and sends its page when the
  data sets are read. A CRB file that cannot be read is now reported when the
  App runs (`runApp()` stops with the error) instead of by `launchCerebro()`.
  `options(CerebroNexus.ui_cache = FALSE)` turns the kept document off as
  well.
- **Start without loading the package first.** The file `start.R` of the
  installed package starts the App behind a web server that needs only httpuv:
  `Rscript <package directory>/start.R --port=3838 data.crb` (or
  `source(system.file("start.R", package = "CerebroNexus"))` and
  `cerebroStart()` in R; see `?launchCerebro`). It sends the kept page, its
  files, the first view and the Viewer Pack files before CerebroNexus and
  Shiny are loaded, then runs `launchCerebro()` and hands the requests it does
  not know to the App. The App answers 0.5 s after the R process starts
  instead of 0.6 s, and the preview of the Projection is on screen 1.0 s after
  the process starts instead of 1.1 s, with a browser that asks as soon as the
  App answers. Its session starts as soon as with
  `launchCerebro()`: its input works 1.0 s after the process starts with
  10,000 cells (1.1 s otherwise). The first process of an installation has
  no page kept and starts as `launchCerebro()` does, and so does an
  installation where the server of the early process cannot be handed on.
- **No byte-code compiling while the first session starts.** R compiles a
  function the second time it is called, and the functions of a session are
  new and called once or twice while its first page is made. A process that
  only runs the App (`Rscript`, and `start.R`) now does without compiling
  until the first session has its page, and collects what it has read and built
  then instead of before the session starts. Started with `start.R`, a browser
  that asks as soon as the App answers has the plot replace the preview 0.45 s
  sooner with 10,000 cells (1.4 s instead of 1.8 s after the page is
  requested) and 0.65 s sooner with 1.3 million (2.2 s instead of 2.9 s);
  with `launchCerebro()` 0.1 s sooner with 10,000 cells. An R session that
  is being worked in keeps its setting.
- **One file for each run of scripts and of styles.** The page names 64 files
  (the scripts and styles of shiny, bootstrap and the other packages the page
  uses, and the Viewer's own), which a browser fetches six at a time over
  HTTP/1.1. The kept page now comes with a second form in which every run of
  scripts, and every run of styles, that follow one another is one file,
  served from `cerebro-bundle/` with a header that lets the browser keep it:
  14 requests instead of 64. On this machine nothing changes; with a round
  trip of 40 ms between browser and App the preview is on screen 0.26 s
  sooner, with 100 ms 0.8 s sooner. An inline script ends a run, so
  everything runs in the order of the page; scripts with `defer` are joined
  among themselves. `options(CerebroNexus.bundle = FALSE)` serves the page as
  it was.
- **The H5 file is hashed once, and not before the first view.** A CRB
  written with its expression in an H5 file records the MD5 of that file, and
  the file was hashed twice in every process before the first session had its
  data: by `launchCerebro()` for the gene count of the overview, and by the
  Viewer when it opened the data set. That is 0.9 s each time for the 234 MB
  file of 10,000 cells and grows with the file. `launchCerebro()` no longer
  hashes it. The Viewer has a background process hash it and asks for the
  answer before it reads expression from the file, so a file with other
  values is refused then, with the same message, instead of when the data set
  is opened. A file that was verified is remembered in the user's cache
  directory by its path, size and modification time, and neither the Viewer
  nor `readCerebro()` hashes it again in a later process. With 10,000 cells
  the plot of a `?page=projection` link replaces its preview 1.3 to 1.6 s
  after the page is requested instead of 2.3 to 2.6 s, and the first process
  of an installation answers 1.8 s after it starts instead of 2.6 to 2.8 s,
  on one Windows desktop. `createShinyApp()` hashes the file when it builds
  an App, as before.
- **Trajectories and spatial sections by cell index.** An H5-backed CRB keeps
  its cell names once, in the H5 file, but still stored the row names of every
  trajectory and of the coordinates of every spatial section: 1.28 million
  barcodes in a 1.3 million cell data set, which made the file take 2.5 s to
  read instead of 0.2 s, and all 800,000 in a CosMx data set of eight
  sections. `saveCerebro()` and the export functions now store such rows as
  rows of the metadata where they are all cells (thin-CRB schema version 4,
  as for repertoire barcodes). `readCerebro()`, `getTrajectory()` and
  `getSpatialData()` give the names back. The Viewer reads no name for a
  trajectory where a Viewer Pack has its rows, and names the cells of a
  spatial section when the section is shown: the other sections keep their
  rows, and no other page waits for any of them. With 1.3 million cells the
  session of the Projection page starts 0.75 s after the page is requested
  instead of 2.9 s, the plot replaces its preview after 2.0 s instead of
  4.8 s, and the session is settled after 2.4 s instead of 5.2 s; the Spatial
  page of a CosMx data set shows its first plot 0.6 s sooner (2.3 s instead of
  2.9 s). A CRB written before opens as before; `convertCerebro()` rewrites it
  (rebuild its Viewer Pack afterwards with `buildViewerPack()`). Earlier
  releases refuse a CRB that stores trajectories or spatial sections this way.
- **Cell names of a view.** A view that is drawn while the cell names file of
  its data set is still being written waits for the file before it gets its
  cell names, instead of receiving every name in a message (29 MB for 1.3
  million cells, which kept the session busy for seconds). The file is also
  kept in the user's cache directory, by cell order: writing it takes a few
  seconds in the background with 1.3 million cells, and the next process of the same
  data set has it at once. A kept file that was not used for 60 days is
  removed.
- **Faster start.** `launchCerebro()` answers its first request sooner: after
  4.2 s -> 2.7 s with 10,000 cells and 8.8 s -> 5.5 s with 1.3 million, from
  the start of the R process on one Windows desktop; the first view of the
  Projection page takes as long as before. `library(CerebroNexus)` no longer
  loads Matrix, plotly, dplyr, DT, shinyWidgets, colourpicker, shinycssloaders
  and mirai (2.1 s -> 0.5 s); their functions are loaded when first used
  (`readCerebro()` loads dplyr, so that the tibbles in a CRB keep their
  methods), and the Viewer loads the ones only some pages need while a session
  is quiet. The
  Viewer's server function is byte-compiled when the package is installed
  instead of at every start, and the data sets are read after the UI is built.
  The finished page is kept in the user's cache directory and read back at the
  next start instead of being built again (0.5 s); it is built anew when a
  Viewer file or a package the page uses changes.
  `options(CerebroNexus.ui_cache = FALSE)` turns that off.

# CerebroNexus 8.1.2

- **Repository clean-up.** Removed files nothing used any more: the
  `scripts/` folder (two Builder checks no CI workflow ran, one of them
  broken), the Builder design notes in `other_documents/` and five Builder
  screenshots no article linked to. The installed package is unchanged.

# CerebroNexus 8.1.1

- **Faster Builder import.** The Builder no longer sorts every value of a
  metadata column to count its levels. A column with more than 100 distinct
  values (continuous values, cell identifiers, clone names) cannot be a group;
  its most frequent values are now counted by hashing. Inspecting a data set of
  1 M cells with 60 metadata columns took 324 s and takes 23 s.
- **Faster H5 export.** `expression_matrix_mode = "h5"` writes a `dgCMatrix`
  straight into the TENx datasets instead of block by block through
  `HDF5Array::writeTENxMatrix()`. The file is laid out as before. Writing
  100,000 cells (198 M values) took 68 s and takes 12 s.
- **A CRB is not read back to build its Viewer Pack.** The export functions and
  `saveCerebro()` hand over the object they have just written, and
  `buildViewerPack()` reads the CRB once instead of twice. An export no longer
  hashes its H5 sidecar a second time. A Builder build of a 100,000-cell CRB
  with an embedded matrix read the CRB four times and reads it once.
- **Group colours show every level's cells.** For a group with more than 12
  levels the colour panel showed 0 cells from the 13th level on. It now reads
  the counts of all levels (up to 100) from the import profile.
- **A Save adopts the caches of a Build that came first.** A Build run before
  the Project existed left its CRBs unregistered, so the Save that created the
  Project built every dataset cache again. The Save now registers those CRBs
  for the datasets that have not changed since; every copied byte is still
  checked against the release's MD5s. Saving 100,000 cells right after a Build
  took 67 s (86 s on Windows) and takes 11 s (20 s).
- **An H5 sidecar is reused when only the configuration changed.** The Builder
  records a digest of the matrix in the sidecar and offers a cache build the
  sidecar of the dataset's earlier cache. It is copied, after its MD5 and
  digest are checked, instead of writing the same 2.4 GB again: that part of
  the cache build takes 7 s instead of 21 s for 100,000 cells. Scripted
  exports (`exportFromSeurat()`) do not hash the matrix and are unchanged.

# CerebroNexus 8.1.0

- **Page links.** `?page=<id>` opens the Viewer on a page (the `initial_page`
  IDs, e.g. `?dataset=TCR&page=immune_repertoire`). The address bar now follows
  the page and the data set being read, so a copied URL reopens them. A
  `/<data set id>` link also works when the App is started with
  `launchCerebro()` or `shiny::runApp()`, not only under Shiny Server.
- Opening the Viewer on a page that needs the data set no longer flashes the
  "Loading dataset" card as the startup cover fades; the card waits until the
  cover is gone.

# CerebroNexus 8.0.2

- CerebroNexus has a logo. It heads the README, replaces the wordmark logo on
  the pkgdown site and appears in the Viewer's About tab, where each heading
  and link now carries an icon.
- Tested with Seurat 6.0.0 (SeuratObject 5.4.0); no change is needed. Seurat 6
  keeps the v5 object and assay classes, and the Seurat, spatial and Builder
  tests give the same results on Seurat 6.0.0 as on 5.5.1. The Spatial
  analysis article shows how to export a 10x Atera object read with Seurat 6's
  `LoadAtera()`, the same way as a Xenium object, and which `LoadAtera()`
  arguments bring the cell outlines and molecules along. Checked with 10x's
  tiny Atera dataset: centroids, cell outlines and molecules reach the `.crb`.
  A test exports an in-memory object of the same shape and checks the cells,
  counts, expression and spatial data that come back, and that the Builder
  picks `nCount_Atera`/`nFeature_Atera`.

# CerebroNexus 8.0.1

- `R CMD check --as-cran` no longer stops in the `readSpatialDataAsSCE()` and
  `convertSpatialDataToCerebro()` examples when 'arrow' is not installed; the
  examples now run only if 'SingleCellExperiment' and 'arrow' are available.
- GitHub CI mirrors CRAN's checks: a check fails on any NOTE other than "New
  submission", a `noSuggests` job runs with only the hard dependencies
  installed, and Windows and macOS checks run on pull requests. The tarball must
  stay under 8 MB.
- A test no longer compares two saves of a Cerebro object byte by byte; their
  source references differ between saves.

# CerebroNexus 8.0.0

- The package is prepared for a CRAN submission. `R CMD check --as-cran` on the
  built tarball reports only the "New submission" NOTE on Windows and Linux,
  and also with the suggested packages unavailable.
- The tarball shrinks from 28.4 MB to about 6 MB. Three vignettes (Seurat
  workflow, SCE/AnnData, Cerebro class) stay in the package; the other guides
  move to `vignettes/articles/` and remain on the website under the same URLs.
  The large demo `.crb` files, the Zarr test stores, the test files that are
  skipped as a whole on CRAN and the Builder's Trekker and Visium examples are no
  longer shipped in the tarball; they stay in git.
- New `downloadDemoData()` downloads the Visium, Slide-seq, MERFISH, Xenium and
  HLA & TCR demo data from the release tag into `tools::R_user_dir()` and checks
  size and MD5. The demo App lists them once downloaded. The Builder's Trekker
  (synthetic) and Visium examples download on first use; offline, the Builder
  says so and the other examples still work.
- Imports drop from 39 to 20 non-default packages. GSVA, qvalue, biomaRt,
  scRepertoire, msigdbr, igraph, stringdist, ggplot2, scales, htmlwidgets,
  httr, future.apply, pbapply and digest move to Suggests. A missing package
  gives an install hint, a reduced but working path, or a message on the Viewer
  page instead of an error. `tidyr`, `base64enc`, `stringr`, `tibble` and
  `tidyselect` are no longer used. The README lists the optional packages with
  one install command.
- `launchCerebroBuilder()` names every missing package it needs (Seurat,
  callr, digest, processx, ps) in one message.
- `createShinyApp()` now explains how to name an unnamed data set. The Spatial
  point-size observer no longer stops the session when the data set has no
  spatial data.
- `launchCerebro()` no longer assigns `Cerebro.options` in the global
  environment.
- The Builder recognises an ASCII RDS saved on Windows (`A\r\n`) by content.
- Every exported function has a runnable example; examples that load
  'SeuratObject' or 'SingleCellExperiment' are in `\donttest{}`, and the
  `getMarkerGenes()` example no longer queries Ensembl.
- Tests run in about 4 minutes under CRAN settings (was about 10): slow Builder
  integration, browser, Node/Chrome, server and subprocess tests are skipped on
  CRAN, at most two processes run, plots go to a null device, and nothing is
  written outside `tempdir()`. The AnnData tests run on the small `.h5ad` and
  `.h5mu` fixtures; the tests that need the Zarr store fixtures run from a git
  checkout only. GitHub CI still runs everything.
- Authors: Roman Hillje, author of the original Cerebro, is listed as
  contributor and copyright holder; Michael Heming, Roman Hillje and Xuesong
  Wang are the copyright holders in `LICENSE`.
- The title is "Interactive Viewer for Single-Cell and Spatial
  Transcriptomics", the description follows CRAN style, `qs` is dropped from
  Enhances, and `CITATION` is a `bibentry()` with volume, issue and pages.
- Documentation links point to https://www.mheming.com/CerebroNexus/, and
  Enrichr and MSigDB links use https.
- `data-raw/DATASETS.md` records the source and license of every shipped data
  set.
- `demo_spatial.crb` is now a 500-cell subset of the real 10x Xenium mouse
  brain demo (`data-raw/build_demo_spatial.R`), replacing a synthetic fixture
  whose generator was never recorded.

# CerebroNexus 7.2.0

- The Immune repertoire SizeDist tab draws in an App whose folder is read-only,
  such as one run by Shiny Server in a container. Building its dendrogram
  (`ggdendro::dendro_data()`) opened R's default graphics device, which writes
  `Rplots.pdf` into the working directory: the tab showed "Could not render
  this plot: cannot open file 'Rplots.pdf'", and where the folder is writable a
  stray `Rplots.pdf` was left behind. The Immune repertoire plotly renderers now
  open a null graphics device for the whole render, plot building included, and
  close only that device.

# CerebroNexus 7.1.0

- An App run by Shiny Server shows its plots again. Shiny Server's SockJS
  transport cannot carry the raw binary WebSocket frames the Viewer sends
  cell-view data in, so pages opened but projections never arrived and datasets
  loaded forever. When Shiny Server started the R process (it sets
  `SHINY_SERVER_VERSION`), the frames now go as base64 text and the browser
  restores them; everywhere else they are sent unchanged. The choice is made
  when the App starts, so an App built on one machine and copied to a Shiny
  Server works as it is. `options(cerebro.sockjs_compat = TRUE)` or `FALSE`
  (or `sockjs_compat` in `Cerebro.options`) forces it. This covers
  `launchCerebro()`, the bundled demo App and Apps written by
  `createShinyApp()`; an App built with an earlier version has to be built
  again to get it.

# CerebroNexus 7.0.1

- The pan-cancer T-cell demo now fills `CTgene` and `CTnt` for 10x cells: 10x
  `V|D|J|C|junction` identifiers are rewritten to the Smart-seq2
  `V_junction_J` layout, and `-` no longer counts as a chain. An identifier in
  any other layout stops the preparation with examples, and a clone call takes
  its identifier and CDR3 from the same chain. A CDR3 that holds the
  assembler's message ("Couldn't find FGXG", 1,290 Smart-seq2 cells) counts as
  missing instead of becoming a clone. Cached T-cell demo data is rebuilt
  (`.viewerTcellVersion` is now 2).

# CerebroNexus 7.0.0

## Package size

- The package keeps three vignettes (Seurat workflow, SCE and AnnData data,
  the Cerebro class); the other guides are articles on the website.
- The spatial, Trekker and HLA & TCR demo data sets and the Trekker and Visium
  Builder examples are no longer installed with the package. `downloadDemoData()`
  downloads the spatial and HLA & TCR demo data sets into the user cache (the
  Trekker demo, derived from vendor data, stays in the source repository), and
  the Builder downloads its two examples the first time they are loaded.
- The human and mouse gene ID tables are stored xz-compressed.

## Input formats in the Builder and the export

- Reads SingleCellExperiment (`convertSCEToCerebro()`, `exportFromSCE()`) and
  AnnData (`convertH5adToCerebro()`, `readH5adAsSCE()`; `.h5ad` and `.h5mu`)
  natively, without Python, through the same export core as Seurat. The `.crb`
  is the hub: Seurat, SCE and h5ad convert to each other through it, and
  `exportToH5ad()` writes a `.crb` back as `.h5ad`.
- From AnnData it also carries scanpy marker tables and category colours,
  Visium tissue images, spatial sections, scirpy TCR/BCR repertoires and
  scanpy / scVelo trajectories. `exportToH5ad()` writes spatial coordinates and
  tissue images back so scanpy and squidpy can draw them, the immune repertoire
  as scirpy's `obsm["airr"]` and each trajectory's pseudotime as an `obs` column.
- SpatialData (`.zarr`) stores are read natively too: `readSpatialDataAsSCE()` and
  `convertSpatialDataToCerebro()` take the cell table, its coordinates (from
  `obsm["spatial"]` or from the annotated shapes) and the tissue pictures placed
  in each section, one spatial section per region. Plain AnnData `.zarr` stores
  open in `convertH5adToCerebro()`.
- CITE-seq data: `extra_modalities =` (MuData, e.g. `"prot"`) and `extra_features =`
  (SingleCellExperiment `altExp`, e.g. `"ADT"`) add the antibody features to the
  expression data as `<experiment>:<feature>`.
- The Builder opens `.h5ad`, `.h5mu` and SingleCellExperiment `.rds`/`.qs2`
  files like Seurat ones (`convertSCEToSeurat()` is the conversion it uses), and
  offers PAGA, scVelo and pseudotime trajectories next to monocle2. A SpatialData
  store can be added as a `.zip` of its `.zarr` folder, and the antibody features
  of an `.h5mu` file (or a SingleCellExperiment's `ADT` alternative experiment)
  are added to the genes as `<experiment>:<feature>`. Spatial
  coordinates arrive as one spatial section per `library_id`, and Visium tissue
  pictures are attached to their sections as images at the position their scale
  factor gives.

## Builder

- Add `launchCerebroBuilder()` for importing data, configuring content, saving
  reusable projects, previewing spatial alignment, and publishing private Viewer
  apps with optional login. Review planned payload targets before publication.
- Preserve dataset and cell identities across export; publish ROI, image alignment
  and content settings through shared contracts consumed by the Viewer.
- `launchCerebroBuilder()` listens on `127.0.0.1` only and warns for any other
  `host`: it reads any path it is given and runs the code inside `.rds` files.
  `max_file_size` limits uploads; a file above it is refused with a message that
  names its size and the limit. In a C locale it switches the character type to
  UTF-8 while it runs. The Builder needs `callr`, `processx` and `ps` (and
  `readxl` for Excel tables), which are suggested packages; it checks them at
  launch and names what is missing.
- Projects: Save writes an editable project with its own copy of each source
  file. A source that has gone missing can be removed from the project or
  replaced by another file when the project is opened. Copies, settings files
  and partial copies that nothing refers to any more are removed by a later
  Save, after an hour.
- Open App starts a built App from the Builder (on its configured port, or a
  free one when that is taken). Loading a dataset and building the output show a
  percentage by step. Without a native file dialog (no `zenity` or `kdialog`),
  the folder and project pickers use a folder browser limited to
  `options(CerebroNexus.builder.server_path_roots)` (default: the home folder).
- A background worker that has used no CPU for a minute gets a notice, and is
  restarted after 10 minutes (2 minutes for previews; reading a very large file
  from a slow disk can look idle). `CEREBRO_BUILDER_WORKER_STALL_TIMEOUT` or
  `options(CerebroNexus.builder.worker_stall_timeout)` sets the seconds; 0 turns
  it off.
- Objects without dimensional reductions, such as an unclustered Xenium
  section, can be built. `exportFromSeurat(projections = character())` exports
  none, and the App then hides the Projection and Linked views pages.
- Immune repertoire: Configure > Specialized content chooses which tabs the App
  shows. Placeholder `CTgene` values ("NA", "None", "nan") count as missing, not
  as clonotypes.
- A metadata column named `cell_barcode` no longer blocks a build: it is
  exported as `cell_barcode_source`, with a notice in Configure.
- Extra material tables are read as text first, so values such as `007`, long
  ids and a gene called `NA` are kept; comma, semicolon and tab delimiters are
  detected.
- `convertSCEToSeurat()` is exported. Spatial sections and their pictures keep
  the same names, and a `library_id` that is missing for some cells stops with
  a message that says so.
- `createShinyApp()` checks the saved MD5 of an h5 expression file and stops
  with an error if the file was replaced, instead of failing at the first read.

## Viewer fixes

- Sign-in limit: failed sign-ins are counted per account name (as typed), and a
  successful sign-in clears only that account. A client on a loopback address,
  or with no address, such as a proxy on the same host, is not counted as a
  client, so only the per-account limit applies. The lockout message is "Too
  many sign-in attempts. Try again in N s.", and expired entries are dropped.
  Users behind one proxy address on another host still share one client
  counter; set `CEREBRO_AUTH_CLIENT_HEADER` (for example `X-Forwarded-For`) to
  count each client address instead. See the login vignette.
- Apps built from large data sets (above the Viewer Pack threshold) show the
  Immune repertoire page: the App's catalog no longer records "no repertoire"
  when the CRB holds only a thin payload.

- Linked views no longer stays busy after it is opened: the output that shows the
  selected cells had no value until the first selection, and shiny >= 1.9 keeps
  an output marked as recalculating until its first value arrives.
- Immune repertoire: the Clone Sharing bars name the chosen sharing unit
  ("Private (1 tissue site)") instead of always saying "sample", and a Group by
  chosen on Clone Sharing no longer becomes the one on Compare and Paired Scatter.
- Opening a saved Trajectory view reports how many of the saved cells the
  trajectory kept ("Restored 31 of 34 selected cells") instead of the number in
  the file.

# CerebroNexus 6.0.0

## New

- AnnData (`.h5ad`, `.h5mu`, `.zarr`) and SpatialData (`.zarr`) files are read
  natively, without Python: `readH5adAsSCE()`, `readSpatialDataAsSCE()`,
  `convertH5adToCerebro()` and `convertSpatialDataToCerebro()`;
  `exportToH5ad()` writes a CRB back as `.h5ad`. The readers are written here
  and not on anndataR, because anndataR 1.2.2 cannot read AIRR (awkward)
  arrays, `.h5mu` files or sharded Zarr v3 stores (nor the SpatialData tables
  in them), and read a 300,000 cell h5ad about 2.2 times slower at the same
  memory. A test compares the h5ad reader with anndataR (skipped where it is
  not installed); to be revisited once anndataR reads sharded Zarr.
- Zarr stores compressed with Blosc (lz4, zstd or zlib, with or without the
  byte shuffle) and arrays of numpy fixed-width strings (`<U`, `|S`) are read.
  Blosc with blosclz, snappy, the bit shuffle or the delta filter, and any
  other codec, stop with their name; a truncated Blosc chunk is an error, not
  zeros. Blosc chunks are decoded in R (lz4, the numcodecs default, at about
  4 MB/s), so re-save a large store with zstd, or use an `.h5ad` file. Zarr
  arrays with a transpose codec are not read.
- `readH5adAsSCE()` says how many `obs` or `var` columns it skipped for an
  encoding it does not read, also with `verbose = FALSE`; a float tissue image
  whose maximum is just above 1 is no longer darkened (its type, not its
  maximum, tells 0-255 pixels from 0-1 ones); the environment variable
  `CEREBRO_PACKAGE_SOURCE` is documented and ignored unless it names a
  CerebroNexus checkout.

# CerebroNexus 5.6.0

## Changes

- `createShinyApp()` exports faster and with less memory. Validating a Viewer
  Pack compares the pack's own cell-order asset with the CRB's cells instead of
  hashing every cell name again, and the preflight validates the pack while it
  has the CRB, so a thin CRB and its H5 cell names are not read a second time.
  On the 1.3 M cell mouse brain data set the first export takes about half the
  time and about two thirds of the memory.
- An App stores its spatial images as flat `spatial-assets/u<md5>.<ext>` files
  and no longer hashes a copied image a second time, which failed on long
  Windows paths.

## Fixes

- External SVG images given as `spatial_images` are drawn as Spatial and Linked
  views backgrounds. The export accepted them and the page offered them, but the
  Viewer dropped them without a message. An SVG with an obvious script,
  `foreignObject`, event handler, `javascript:` URL or entity declaration is
  refused, and the image response carries a sandboxing
  `Content-Security-Policy`, so an SVG opened as a document cannot run script.
- `createShinyApp()` no longer refuses two `cerebro_data` entries that name
  the same CRB: the file is reused under both labels and the bundle holds one
  copy of the CRB and its H5 file per label.
- Copying a directory into the bundle on Linux and macOS follows symbolic links
  inside it, so the App stays self-contained, and a copy that must not
  overwrite leaves an existing target alone.
- `saveCerebro()` of a read CRB with spatial molecule sidecars to another
  directory no longer looks for the sidecar next to the output file.
- Spatial tables whose coordinate columns are called `X`, `Y` or `ID` are read
  by their lower-cased names; before, a table with `ID, X, Y` used `ID` for both
  coordinates.

# CerebroNexus 5.5.0

## New

- Two more large demo data sets for `run-demo.R`, for the pages the existing
  ones do not exercise at this size. `Rscript run-demo.R --data=cosmx` prepares
  and opens the NanoString CosMx SMI non-small-cell lung cancer data set (eight
  sections, 960 genes, one spatial entry per section; Spatial and Gene
  expression pages). `--data=tcell` prepares and opens the Zheng et al. (2021)
  pan-cancer T-cell atlas (397,810 cells, 316 patients, 21 cancer types, 168,901
  cells with TCR sequences, and the published CD8 exhaustion pseudotime;
  Immune repertoire and Trajectory pages). The Viewer reads the files named by
  `CEREBRO_COSMX_DEMO_CRB` and `CEREBRO_TCELL_DEMO_CRB`, which must name a
  `.crb` with an adjacent `.h5` file like the two earlier variables.
- `run-demo.R` takes the data sets as `--data=1m,ren,cosmx,tcell` and prepares
  only the mouse brain without it. `--ren-only` is now `--data=ren`, and
  `--no-browser` is gone: the Viewer always opens in the browser.
  `--prepare-only` stays. Each prepared data set also gets a compressed twin of
  its H5 file, listed in the data set menu as "<name> [compressed]".
- The scripts are `data-raw/large-demo/prepare_viewer_cosmx_data.R` and
  `prepare_viewer_tcell_data.R`. Downloads are checked against the published
  size and MD5, resumed after an interruption, and not repeated; the result is
  built in a temporary folder and published with a `demo-version` stamp, so a
  stopped run leaves no half-finished data set and a changed version builds
  again. Sources, licences and changes to the data are in `cosmx.ATTRIBUTION.md`
  and `tcell.ATTRIBUTION.md`; no data file is committed.
- The trajectory page accepts a trajectory with the method name
  `published_pseudotime` (shown as "Published pseudotime"), for a pseudotime
  that comes with a data set rather than from a method run in CerebroNexus.

## Changes

- Seurat 5.0 or later is required (`DESCRIPTION` already said so); an older
  Seurat is refused with a message, and Seurat 4 objects are no longer read.
- The HLA & TCR Motifs network is drawn in the browser, so `visNetwork` is no
  longer a dependency; the page needs `stringdist` and `igraph`.
- The prepared mouse brain demo data set is version 3: an existing
  `1m/cerebro-v2` folder is not reused, and `run-demo.R --data=1m` builds it
  again.
- `readCerebro()` opens an H5-backed data file without loading HDF5Array: the
  cell names are read from the H5 file with rhdf5, and the expression matrix is
  attached when `$expression` is first used. Reading the 1.3 and 1.5 million
  cell demo data sets takes about 1 s instead of 3-5 s.
- An H5-backed CRB stores repertoire barcodes that are cells of the data set
  as cell indices (in the CRB or its `.immune` sidecar; thin-CRB schema
  version 4, written only when there are such barcodes). `getImmuneRepertoire()`
  returns them as barcodes. Reading the Ren repertoire takes 3.8 s instead of
  5.0 s. CRBs written before read as before; an earlier release refuses a
  version 4 CRB with an error naming the schema version.
- The Viewer Pack stores the immune repertoire as integer columns
  (`immune/encoded.qs2`, `immune_encoding` in the manifest) and the HLA motif
  segments without scRepertoire's clone strings. Rebuild the Viewer Pack of a
  data set built before (`buildViewerPack(<crb>, overwrite = TRUE)`; the large
  demo data sets rebuild themselves). Until then, and for a data set without a
  Pack, the Immune repertoire page encodes the repertoire in memory, says so,
  and keeps the result in the user cache folder (`CEREBRO_IR_CACHE` changes
  it): 21 s on the first start and 8 s after it on the 1.46 M-cell Ren data set,
  1.1 s with a rebuilt Pack. The encoding is version 2: the order of equally
  large clones in Compare is now the byte order of their names, not the
  locale's, so a Pack with an earlier encoding counts as outdated and is
  rebuilt by the large demos.
- `saveCerebro()`, `exportFromSeurat()` and `exportFromSCE()` build a Viewer Pack
  above 100,000 cells (was 500,000), so mid-sized data sets get one too.

## Viewer

- Point size, opacity, labels, borders, square layout, "% of cells", the
  pseudotime chart sliders and the HLA node size apply in the browser as the
  control moves, also while R is busy.
- Pages open faster: the page's own resources are sent first, the data set is
  prepared while Data info is shown, and Viewer Pack files are hashed once per
  file version.
- Spatial applies group filters in the browser and draws a new sample's
  section without waiting for its controls; "Split by" works again.
- Immune repertoire draws every tab from the encoded repertoire. Diversity is
  computed in the app (equal to scRepertoire for the same seed) and follows
  "Order groups"; it leaves out empty group combinations and samples without
  cells on the chosen chain, where scRepertoire returned zeros or an error.
  SizeDist uses the empirical clone-size profile for every data set. Paired
  Scatter follows the point size and opacity controls (default opacity 0.8).
- "Expression in selected cells" leaves out cells hidden by a group filter.
- Region outlines stay on when a filter or ROI rebuilds the Spatial frame.
- An error figure in Immune repertoire is no longer shared with other
  sessions.

# CerebroNexus 5.4.0

## Viewer

- Share is offered on the grouped Immune repertoire Clonal projection too. An
  opened view comes back grouped, with its selection in its panel.
- Gene expression summaries taller than four screens keep updating; they used
  to need a quarter of themselves on screen.
- The spatial renderer takes a background image only from the resolved
  descriptor, and finds rotation and geometry by dataset id, not `.crb` path.
- Focus and Clear work the same on every page, and each page keeps its own
  selection and Focus while another page is open.
- The HLA & TCR Motifs network says why it draws nothing instead of spinning.
- Clicking a plot after brushing keeps the brushed outline.
- The Linked views panel button is now Enlarge / Restore, so Focus only zooms
  to the selection; the plot toolbar floats in the plot's top-right corner.
- Background tasks see libraries added at run time (`.libPaths()`, renv); with
  mirai or qs2 installed there, they used to stop silently.
- Linked views paints its first frame in the configured colours; it used to
  flash the default palette first.
- The Focus button turns off when a data set, projection or clone layout
  replaces the view under it, and follows a restored view.
- A restored view stops waiting for its render at the first click, key press or
  scroll, so a later render cannot undo what was done meanwhile.
  A filter or subsample change does not end that wait, and a selection
  emptied by one takes its brushed outline with it.
- Gene expression summaries keep updating however tall they are, and when the
  gate changes size in place.
- The plot toolbar of a short plot wraps into a second column and keeps clear
  of the minimap.
- Linked views, Spatial and the other plot pages follow the window while it is
  resized: the last plot no longer drops to a second row (a classic scrollbar,
  a fractional width or a drag inside a step did that), the height follows the
  window instead of moving in 24px steps, a plot is resized once per frame,
  and a page whose controls render late (Spatial) is refitted. A resize at the
  bottom of a scrolled page no longer grows the plots, and a last, shorter row
  of plots starts at the left edge.
- The Data info bars take the colour of their category, as on the other pages.
  Only hex, named and plain rgb()/hsl() colours are used as a bar fill.

# CerebroNexus 5.3.1

## Fixes

- Fixes `exportFromSCE()` failing on an object whose only reduction is PCA,
  and ignoring `use_delayed_array = TRUE`.
- Fixes `createShinyApp()` dropping the spatial molecule sidecars of every
  data set when one data set before them had none.
- Fixes `convertSeuratToCerebro()` failing when `most_expressed_genes` holds a
  non-table element, `getMarkerGenes()` failing with the default
  `organism = NULL`, and the gene lists of `performGeneSetEnrichmentAnalysis()`
  results carrying a stray space after every gene.
- Fixes the Linked views group filters on a group that is not the one coloured
  at start, for example `celltype` on the Trekker example: filtering it showed
  a stale picture or empty panels, because its per-cell values had not been
  loaded. The filter now loads them and then shows the cells that pass every
  filter; the colouring stays as it was (#222).

## Internal

- Internal clean-up with no change in behaviour: `exportFromSCE()` and
  `exportFromSeurat()` share their builders, and repeated code in the analysis
  helpers, `createShinyApp()` and the `Cerebro` class is merged.
- The expression backend types are listed once, in
  `inst/viewer/core/crb_contract.R`, and the export file-name stem is computed
  by one helper. A failed first load of the shared CRB contract is no longer
  cached as an empty environment.

# CerebroNexus 5.3.0

This release removes the remaining compatibility code for files, arguments and
dependency versions that no current release writes or needs. **Some calls and
stored files that 5.2.0 accepted now fail with an error that says what to use
instead**: see "Stored files" and "Calls that now fail" below.

## Stored files

`readCerebro()`, `launchCerebro()`, `createShinyApp()` and the Viewer now also
reject, with "uses a retired format", a `.crb` that

- was written by an exporter older than the `getHLATyping()` (2.3.0),
  `getTrekker()` (2.2.0) or `getMethodsForEnrichedPathways()` (after 1.7.0)
  accessors;
- holds a spatial entry with the singular `histology_image` /
  `histology_image_bounds` fields instead of `histology_images`;
- holds spatial molecule tables inside the `.crb` instead of in the
  `<stem>.spatial/` sidecar, or has a `getSpatialData()` without
  `hydrate_molecules`.

`convertCerebro()` upgrades all of these in place: it rebuilds the object on the
current class, converts a singular image to `histology_images` and moves molecule
tables into the sidecar.
The Viewer no longer carries guards for objects that lack an accessor, so a
current `.crb` is the only supported input.

## Calls that now fail

- **Seurat layers.** A requested layer that does not exist is an error in
  `exportFromSeurat()`, `convertSeuratToCerebro()`, `calculatePercentGenes()`,
  `getMostExpressedGenes()`, `addPercentMtRibo()` and
  `performGeneSetEnrichmentAnalysis()`; no other layer is substituted. Before,
  an RNA assay with only `counts` exported at the default `slot = "data"`
  silently exported `counts`. The message lists the layers that exist; the fix is
  `slot = "counts"` (or running `NormalizeData()`).
- **`createShinyApp()` spatial arguments.** `spatial_images_flip_x/_y`,
  `spatial_images_scale_x/_y` and `spatial_images_offset_x/_y` are removed; use
  `spatial_image_settings`. `spatial_images = c(Dataset = path)` and a
  per-dataset numeric `spatial_plot_rotation` are rejected with the nested form
  to use: `spatial_images = list(Dataset = list(<spatial entry> = c(label =
  path)))`, `spatial_plot_rotation = list(Dataset = list(<spatial entry> = 90))`.
  `expression_point_size`, `expression_point_opacity` and
  `expression_percentage_cells_to_show` in `cerebro_options` are rejected (they
  never had an effect); use `point_size`, `point_opacity` and
  `percentage_cells_to_show`.
- **`addSpatialData()`** and `@misc$cerebro_spatial_images` reject the singular
  `histology_image` fields.
- **Seurat v4 Visium images** (`VisiumV1`) are rejected by `exportFromSeurat()`
  and `convertSeuratToCerebro()`. Rebuild the image as a `VisiumV2` image
  (`Load10X_Spatial()`) or drop it from `object@images`; non-spatial Seurat v4
  objects still export. `SlideSeq` and `STARmap` images, which Seurat 5 still
  builds (`ReadSlideSeq()`, `LoadCurioSeeker()`, `LoadSTARmap()`), keep
  exporting.
- **`launchCerebro()`** needs unique, non-empty names when `crb_file_to_load`
  has more than one file, for example `c(sampleA = "a.crb", sampleB = "b.crb")`.
  Unnamed multi-file launches no longer get `legacy-N` ids.
- **Links.** `?dataset=` and `/name` links match only the dataset id (the name
  given in `cerebro_data` or `crb_file_to_load`), no longer the file name. A
  `?dataset=` link that matches no id opens another dataset with a warning that
  says so.
- `getMethodsWithEnrichedPathways()` is removed; use
  `getMethodsForEnrichedPathways()`.
- The display setting `gene_plotting_order = "Random"` is rejected; it never
  shuffled cells. Use `"Input order"`.

## Viewer

- Viewer Packs are checked by their schema version only. The
  `projection_identity_version` and `violin_summary_version` markers are no
  longer written or checked; every release with Viewer Packs (5.0.0 and later)
  wrote both, so no released pack is affected. A pack built by development code
  before 5.0.0 is no longer refused and has to be rebuilt with
  `buildViewerPack()`.
- Saved specialist views whose canvas viewport uses `x0/x1/y0/y1` are rejected
  on import; views saved by the current Viewer are unaffected.
- The Data info page no longer rebuilds category summaries that older code had
  truncated to ten entries.

## Dependencies

- Minimum versions are raised so the compatibility code could go: R 4.4.0,
  GSVA 2.0.0 (the `gsvaParam()` API only), msigdbr 24.1.0 (the
  `collection`/`msigdbr_collections()` API only) and ggplot2 3.4.0 (`linewidth`).
  R 4.4.0 follows from GSVA: GSVA 2.0.0 is part of Bioconductor 3.20, which
  needs R 4.4.
- `%||%` now comes from rlang; `R/utils-compat.R` is removed.

## Immune repertoire

- The Clonal projection grouped by a metadata column is no longer a static
  72 dpi image. Every group is a panel of the same interactive canvas as the
  ungrouped view, titled with its group and the number of cells that carry the
  receptor: zoom, hover and box or lasso select work in each panel, and a
  selection lists exactly the cells drawn in the panel it was made in. A column
  with more than 12 groups among the cells shown is not drawn (filter its groups
  or choose another column); a notice says so, and also when no cell or only
  some cells have a value in the column.

## Example data

- The example data sets in `inst/extdata/examples/` keep at most 100 genes
  (before: up to 1,500) and a random subset of their cells (1,000 to 3,000).
  Marker genes come first, but the 100 genes cannot hold every gene the
  analysis tables name: in `example.crb` 89 of the 1,911 marker genes, 32 of the
  182 most expressed genes and 45 of the 721 enriched-pathway genes are in the
  matrix, so those tables list genes that Gene expression cannot show. They stay
  embedded; `demo_spatial_merfish.crb` was converted to the current format.
- Every example is reproduced by running `data-raw/subsample_demos.R` and then
  `data-raw/shrink_demos.R` on the examples of 5.2.0; see `data-raw/README.md`.
  The Trekker example keeps all 50 nuclei with a positioning-evidence image.
- The three Xenium background images were recompressed without loss, and the
  unused `example.h5` was removed.

# CerebroNexus 5.2.1

## Fixes

- Share on a single-plot page (Projection, Spatial, Immune repertoire and the
  other pages with a Share button) works in a session that has not opened
  Linked views yet. The Share dialog's download and open requests are answered
  by the Linked views server, which was loaded only when that page was opened,
  so both requests timed out with "Download did not finish" or "Open did not
  finish".

# CerebroNexus 5.2.0

This release removes the BPCells expression storage and several retired storage
forms. **A `.crb` written by an older release may no longer open**: see
"Migrating existing files" below. External expression is now stored only in an
H5 file next to the `.crb`, and the large demo data sets can be rebuilt as H5 in
minutes.

## Storage

- `expression_matrix_mode` of `exportFromSeurat()` and `convertSeuratToCerebro()`
  is now `"embedded"` or `"h5"`. The BPCells storage mode is removed; the `h5`
  backend was the faster reader in the 2026-10-18 scale run. The recorded
  benchmark results, including the BPCells measurements, are kept as history in
  `inst/extdata/benchmarks/` and the "Large-dataset benchmarks" article.
- An H5-backed `.crb` is now thin (CRB schema version 3). The cell names are
  kept once, in the H5 file (`/expression/genes`), and the `.crb` stores only a
  checksum and the cell count instead of repeating them in `meta_data` and every
  projection. The Viewer still defers the cell names until a page needs them, so
  opening a data set reads no more than before. Opening compares only the cell
  count; the Viewer refuses an H5 file whose cell names do not match the `.crb`
  when the names are first read, which is at the latest before any gene
  expression is read. H5 `.crb` files from 5.1.x, which carry
  their cell names, keep opening.
- The immune repertoire of a large H5-backed data set is stored in a sibling
  file `<stem>.immune.qs2` (`.rds` with `codec = "rds"`) that the package
  writes itself: `exportFromSeurat()` and `saveCerebro()` gain
  `immune_sidecar = c("auto", "always", "never")` and
  `immune_sidecar_threshold` (100,000 rows). The Viewer lists samples and chains
  from the descriptor and loads the file when the Immune repertoire page needs
  it; `createShinyApp()` copies it into the bundle.
- The host-side overrides `expression_matrix_h5`, `expression_matrix_BPCells`
  and `expression_matrix_mode` are removed from `launchCerebro()`, and the
  matching `cerebro_options` entries from `createShinyApp()`, which now stops
  with an error when `cerebro_options` still contains `expression_matrix_h5` or
  `expression_matrix_BPCells`. A `.crb` finds its matrix through its own
  descriptor, relative to its own directory.
- `Cerebro` no longer has the `bcr_data` and `tcr_data` fields or
  `addBCRData()` / `addTCRData()`. `getBCR()` and `getTCR()` now return the BCR
  or TCR rows of the unified immune repertoire. `exportFromSeurat()` still
  accepts `@misc$tcr_data` / `@misc$bcr_data` as input and merges them into that
  repertoire.
- The Nix environment (`create_env.R`, `default.nix`) no longer provides
  BPCells. Reading a Seurat object whose layers are BPCells matrices still needs
  BPCells installed; exporting such an object is not supported (bring every
  layer into memory first).

## Migrating existing files

`readCerebro()`, `launchCerebro()`, `createShinyApp()` and the Viewer stop with
"uses a retired format" for a `.crb` that has no expression-backend descriptor,
uses thin schema version 1 or 2, still holds `bcr_data` / `tcr_data`, keeps its
immune repertoire in a retired sidecar layout, or is a pre-spatial
`Cerebro_v1.3` object.

- `convertCerebro("x.crb")` upgrades a missing descriptor, `bcr_data` /
  `tcr_data` and a pre-spatial object in place, and rewrites a 5.1.x H5 `.crb`
  as a thin one.
- A `.crb` whose matrix is stored in a retired external layout (the BPCells
  directory, thin schema 1 or 2) cannot be converted. Re-export it from the
  source object with `exportFromSeurat(expression_matrix_mode = "h5")`, and
  delete the old matrix directory afterwards.
- The shipped example `demo_hla_tcr_dextramer.crb` had no descriptor and was
  converted.

## Large demo data

- The scripts that download and prepare the one-million-cell mouse brain and the
  Ren et al. COVID-19 atlas moved from `tests/demo/` to `data-raw/large-demo/`,
  with a README that says how to run them (`Rscript run-demo.R`). They are not
  part of the test suite. `run-demo.R`, `.Rbuildignore` and the tests that read
  the scripts follow.
- Both scripts write the expression matrix as the H5 file next to the `.crb`
  (and the Ren immune repertoire as `<stem>.immune.qs2`), through the new helper
  `h5_transposed_write.R`. `HDF5Array::writeTENxMatrix()` can only write one
  gene after the other, so a source stored by cells was scanned from start to
  end for every block of genes; the first mouse brain build did not finish in
  26 minutes. The helper transposes in two passes instead: pass 1 reads the
  cells once, in chunks and on several R processes (an AnnData matrix stored as
  CSR is read from its arrays), and writes one scratch file per chunk; pass 2
  assembles blocks of genes from those files and appends them to the H5 file.
  The layout is the one `writeTENxMatrix()` writes. On an 8-core machine with 4
  processes the mouse brain (1,000,000 cells) took about 8 minutes and the Ren
  atlas (1,462,702 cells) about 7 minutes, with the sources already local.
  `CEREBRO_DEMO_WORKERS` sets the number of processes (default 2; each needs
  about 3 to 5 GB of memory, an estimate).
- The mouse brain demo now uses all 1,306,127 cells of the 10x matrix instead
  of 1,000,000 evenly spaced ones, and is labelled "10x E18 mouse brain
  (1.3M)". Its cached analysis is stored as `mouse_brain_e18_sketch.rds`. The
  file and function names still say `1m`.
- The mouse brain script reads `CEREBRO_LARGE_CACHE` like the Ren script, so an
  existing download is found. It prepares the data in `1m/cerebro-v2/` with a
  `demo-version` stamp, as the Ren script does in its `cerebro-v2` folder, so a
  mouse brain built by an earlier release (1,000,000 cells, folder `cerebro`) is
  not taken for the 1.3M data set. The earlier files are left in place.
- `CEREBRO_1M_DEMO_CRB` and `CEREBRO_REN_DEMO_CRB` must name a `.crb` with an
  adjacent `.h5` file (before: an adjacent `.bpcells` directory). The demo data
  built by an earlier release has to be built again.

## Fixes

- `convertSeuratToCerebro()` accepts `h5_compression_level`, `immune_sidecar`
  and `immune_sidecar_threshold` and passes them to `exportFromSeurat()`; before,
  it always wrote an uncompressed H5 file and could not control the sidecar.
- Re-exporting with `exportFromSeurat()` or saving with `saveCerebro()` removes an
  immune repertoire sidecar of the replaced CRB that the new CRB no longer uses
  (a file another CRB in the directory still points to stays), and
  `saveCerebro()` no longer leaves a staged sidecar behind when a later step
  fails. An object whose repertoire already sits in a sidecar keeps pointing to
  it whatever `immune_sidecar` is; see `?saveCerebro`.
- `immune_sidecar` and `immune_sidecar_threshold` come after `verbose` in
  `exportFromSeurat()`, so the position of the arguments before them is the same
  as in 5.1.3.
- The Viewer checks the H5 file's cell names against the `.crb` before it reads
  gene expression, so expression of another data set with the same number of
  cells is no longer painted onto a thin `.crb`. The refusal is written to the
  log.
- The "uses a retired format" error says to re-export the file with
  `exportFromSeurat()` when `convertCerebro()` cannot repair it (a BPCells or thin
  schema 1 or 2 `.crb`); before, it sent every such file to `convertCerebro()`,
  which then refused it.
- `convertCerebro()` stops on an `expression_backend` that is not a descriptor
  instead of writing the file as embedded.
- `convertCerebro()` no longer rejects an `output` in the same directory on
  Windows because of a path-separator mismatch.
- A background read of a `.crb` that does not finish within 30 s (for example
  when the worker R process cannot load its packages) no longer leaves the
  dataset switch waiting forever; the Viewer reads the file in the foreground.
  The 30 s count from when the switch starts to wait, not from when the read
  began, and the end of an abandoned read no longer discards a newer one.

## Documentation

- The H5, thin-CRB and immune-sidecar changes are described in the vignettes on
  H5 expression, self-contained apps, shinyapps.io hosting, data integrity,
  million-cell artifacts, immune repertoire analysis, the Cerebro class, Seurat
  v5 layered assays and the Seurat workflow. The benchmark article keeps its
  BPCells measurements as history and says that BPCells storage was removed in
  5.2.0.

# CerebroNexus 5.1.4

- Fixes Data info taking 13 to 21 seconds to open a large dataset when the app
  has no prebuilt dataset catalog, as in `run-demo.R`; the 1.46-million-cell
  Ren et al. atlas now opens in about a second. The page counts categories
  without copying the metadata, takes the gene count and projection names from
  the first-frame cache instead of reading every cell name, publishes the
  projection resources after it is painted, and renders category bars as one
  string. The Viewer also reserves heap at start-up when a large CRB is
  configured, so opening it no longer triggers a full garbage collection.

# CerebroNexus 5.1.3

- The "Large-dataset benchmarks" article now reports the 2026-10-18 Scale run
  that compares embedded, BPCells and H5 storage from 1k cells up to each full
  dataset: setup, full-size medians and both figures, read from a small summary
  table in `inst/extdata/benchmarks/`.
- The expression-backend benchmark, the Viewer benchmarks and smoke checks,
  their results and the paper figures moved to
  [duocang/CerebroNexus_paper_code](https://github.com/duocang/CerebroNexus_paper_code).
  `tests/bench/` is gone; the data preparation used by `run-demo.R` and its
  tests is now in `tests/demo/`.
- `exportFromSeurat()` writes the H5 expression file at gzip level 0 (stored
  without compression; the shuffle and deflate filters are still applied),
  because export and read speed matter more than disk size. The file is about
  7 times larger than at HDF5Array's default level 6, e.g. about 69 GiB instead
  of 10 GiB for 1.5 million human prefrontal cortex cells. The new
  `h5_compression_level` argument sets the level; use 6 to save disk space.
- BPCells is no longer installed with the package: `DESCRIPTION` drops the
  BPCells remote. Reading BPCells-backed Seurat objects still needs BPCells
  installed.
- Fixes the HLA motif network's Focus button showing as off right after a
  selection was focused, when the server's selection reply arrived after the
  click.

# CerebroNexus 5.1.2

- Fixes embedded background images above about 750 KB being cut short, which
  left their last rows transparent.
- Fixes Spatial sessions ending when a gene was chosen before Gene expression
  had been opened, or when a dataset switch left a gene the new dataset lacks;
  a session that ends can no longer stop the whole app.
- Moves the expression colour scales shared by Spatial and Gene expression to
  `viewer/core/`, and the deferred-page test now also catches calls made by
  string or function reference.

# CerebroNexus 5.1.1

- Background images now open at full opacity (1.0) instead of 50% in Spatial,
  Linked views and Trekker. A configured or saved `image_opacity` still applies.
- Fixes background images drifting away from their cells in a rotated scene,
  such as the MERFISH demo. The image rotates in data space about the origin,
  the same way `spatial_plot_rotation` rotates the cell coordinates.
- Declares only the packages the code uses: `httr` is now a Suggests entry,
  and the unused `formattable` and `reshape2` are no longer listed. The Nix
  environment (`create_env.R`, `default.nix`) drops `data.table`, `formattable`
  and `shinyvalidate`, and `create_env.R` groups its packages by role.
- Internal clean-up with no change in behaviour: shared helpers replace
  duplicated code in Spatial, Linked views, Trekker and `cell_views.js`, and
  unused reactives, outputs and CSS rules are removed.

# CerebroNexus 5.1.0

- Adds Viewer Packs: `buildViewerPack()` writes a sidecar directory next to a
  `.crb` file so that large data sets skip re-reading the object on every
  session, and `saveCerebro()` builds one automatically above 500,000 cells.
- Spatial scenes are grouped by sample and ROI, and background images are
  delivered per session: the browser receives a private URL for the file it is
  allowed to see instead of a data URI or a filesystem path. The Background
  image picker holds one removable chip and is hidden for data sets that
  configure no image.
- Background images open at 50% opacity unless `image_opacity` is set in
  `spatial_image_settings` or saved with an embedded image's alignment; the
  setting applies in Spatial, Linked views and Trekker.
- Linked views selects the section whose background is adjusted from a picker
  instead of a tab strip, with one switch that shows or hides every background
  image.
- Ordinary projection views share one author configuration: legacy per-page
  overrides such as `expression_point_size` no longer shadow it, while
  `spatial_*` settings still apply to Spatial.
- The data set selector drives one data set context, so progress, results and
  hover metadata started for a previous data set are discarded instead of being
  applied to the new one.
- Keeps the "UMAP layout" shortcut on Immune repertoire once its plot is painted.
  The values Shiny reports for re-created tab and grouping controls are no longer
  mistaken for edits, which used to hide the shortcut for the rest of the visit.
- Fixes the page loader staying on "Preparing the current view…" after a dataset
  switch rebuilt a page's result once its value had already arrived, which left
  Extra material tables rendered but unreachable until another page was opened.
- Fixes an uncaught client error for an output that fails without a bound
  element. It aborted the rest of Shiny's message frame, so a page that became
  unavailable for a dataset announced the return to Data info without
  performing it.
- Keeps Gene expression selections stable while switching datasets, rejects
  late gene-search results, and confirms a finished plot only for the current
  dataset generation. Defers updates to off-screen expression summaries until
  they are visible, while retaining already computed plots during scrolling.
- Makes visualization parameter bars fill available space automatically, giving
  multi-select fields more room and wrapping controls on narrower screens.
  Groups selectors and Settings fields also fill their available space. Removes
  JavaScript chip-width measurements in favour of responsive CSS.
- Adds Composite RGB and Separate channels layouts to Gene expression. RGB
  starts with the first three available selected genes, retains manual channel
  assignments across display-mode switches, and preserves the full gene list.
  Genes chosen in the channels are added to the gene list when leaving RGB.
  Separate channels retains the composite's per-channel intensity scaling.
- Fixes switching from mean expression to packed multi-gene panels getting stuck
  before the first paint completes.
- Speeds up loading and switching data sets. Data info shows a catalog data set
  without reading the whole `.crb`, each data set is loaded once per request,
  cell fingerprints and Viewer Pack checksums are computed once per process,
  and HDF5 expression is attached on first use.
- Pages stop computing in the background once left: Overview, Gene expression
  and Trajectory no longer rebuild their frames or read expression for a page
  that is not shown.
- Reduces work on common interactions with large data: Overview reuses
  downloaded cell IDs for recolours and applies "% of cells" in the browser when
  a Viewer Pack is present; selections are identified by cell IDs instead of
  coordinate strings; Gene expression keeps expression values across plot
  option changes and refreshes summaries only when their inputs change;
  Trajectory and Spatial apply point size and opacity without a new frame.
- Spatial computes its first frame once, normalizes sections and ROI scopes
  once per input, and serves embedded background images by private URL instead
  of resending them with every frame.
- Trajectory colours its default (main group) view from the Viewer Pack, and
  Linked views loads further projections from the Viewer Pack over HTTP instead
  of the websocket.
- Speeds up Immune repertoire Clone Sharing parsing and stops tab visits from
  recomputing settled results; toolbar choices are kept when switching tabs.
- Fixes HLA/TCR motifs reusing the previous chain's segments after a chain
  switch, and an uncaught client error when Gene expression loads before Shiny
  connects.
- The browser benchmarks in `tests/bench` run installed candidates by default
  (`VIEWER_BENCH_LOAD=load_all` keeps the source-tree mode) and no longer stall
  on Data info.

# CerebroNexus 5.0.2

- Completes the source-test cleanup across Viewer modules, transport, dataset
  lifecycle, authentication and benchmark tools. Tests now execute renderers,
  Shiny consumers, browser interactions and command-line stages; JavaScript
  fixtures execute complete scripts instead of matching source formatting (#163).
- Reuses the shared Share button in Linked Views, removes duplicate toolbar and
  button styling, and simplifies overlay dragging and responsive sizing.
- Replaces compact-layout source assertions with component output and browser
  checks across all eight visualization pages, including sharing, selection
  clearing, HLA focus, IR sharing visibility and drag cancellation (#163).
- Exercises dataset loading progress, hidden HLA/Trekker consumers, deferred
  Trajectory panels and benchmark correctness with runtime tests instead of
  assertions about source spelling (#163).
- Keeps Share buttons disabled while a dataset switch or reconnect waits for
  a current plot. Adds runtime coverage for HLA allele synchronization,
  reordered Trajectory data, stale frames and reconnect recovery.
- Keeps settings drawers open during global Shiny value notifications; only
  replacement of their containing output closes them.
- Honors disabled per-cell hover while still loading cell IDs on demand.
- Removes the optional JavaScript parser dependency from tests and keeps
  browser checks in development mode while package checks respect CRAN settings.

# CerebroNexus 5.0.1

- Reduces the nine bundled demo CRBs from 30.26 to 21.22 MiB (about 30%) through
  stronger build-time compression and a maximum of 1,500 expression genes per
  demo. Smaller panels remain whole; available demonstration markers,
  myelination genes and Trekker Moran genes are protected.
- Preserves all demo cells, UMAP and spatial coordinates, metadata, precomputed
  analyses, images and exact expression values for retained genes. Gene search
  and new gene-set analyses are limited to the exported panel. User-supplied
  datasets and application codec defaults are unaffected.
- Shares the final export policy across active demo builders, uses the public
  CRB reader/writer and fixes Spatial background-image insertion to use the
  named image collection.
- Replaces formatting-sensitive Viewer test assertions with parsed R expression
  checks and a behavioral check for Spatial's empty-selection early return.

# CerebroNexus 5.0.0

## Viewer

- Adds a shared accelerated renderer with WebGPU and WebGL2 fallback for large
  projections, Linked Views, Gene Expression, Spatial, Trajectory and repertoire
  views, preserving zoom, hover and coordinated selection.
- Uses compact binary transport, canonical cell indices, reusable geometry and
  deferred metadata to reduce large-dataset transfer and preparation costs.
- Fixes remounted views, Gene selection summaries and tables, progress lifecycle,
  pinned tooltips and stale-result rejection when switching datasets.
- Refines navigation, typography, responsive layouts, loading and empty states;
  improves keyboard access, focus, status announcements and reduced motion.
- Restores colored sidebar icons and provides a default-on Linked cell hover
  switch in the toolbar, independent of zoom, selection and Data Info settings.
- Avoids repeated IR preparation and metadata joins, reuses Groups counts, and
  computes exact native Abundance, SizeDist and Homeostasis summaries where
  supported while preserving analytical fallbacks.
- Defers inactive-page work and optional trajectory/IR content; bounds process
  caches and shared prefetch tasks without changing expression precision.
- Includes an opt-in million-cell mouse-brain demo and reproducible benchmarks.
  Historical timing series retain their original source and readiness boundaries;
  they are not a universal page-loading guarantee.

## Data format and I/O

- Adds `saveCerebro()`, `readCerebro()` and `convertCerebro()` with automatic legacy
  RDS compatibility and qs2 support. Thin CRB v2 and Viewer Packs preserve lazy
  backend access, stable cell fingerprints and portable first-frame assets.
- Supports gene-major BPCells storage and batch expression reads, restoring
  canonical cell order after storage-order access; existing backends remain
  compatible.
- Supports lazy large-repertoire sidecars and compact repeated metadata, including
  the Ren atlas's paired TCR/BCR repertoire and published t-SNE projection.
- Streams delayed-matrix exports without whole-matrix dense realization, and
  bounds external enrichment request time and error handling.

## Packaging

- Removes application-specific container recipes and the direct OpenSSL package
  dependency. Dataset bundle filenames remain unchanged.
- Consolidates this PR's development NEWS entries into one 5.0.0 release; earlier
  released versions below are unchanged. Nix remains the CI environment.

# CerebroNexus 4.4.3

## Viewer

- Visualization pages use compact, consistent controls and selection actions
  to leave more room for plots without layout shifts.
- Legends, action buttons, and Immune Repertoire/HLA tabs share consistent
  styling.

# CerebroNexus 4.4.2

## Viewer

- Plotly charts use Linked views-style toolbars that switch from horizontal to
  vertical when their panel is narrow; Sankey diagrams no longer show
  Cartesian-only controls.
- Viewer tabs keep a stable size on hover, gene selectors remain above their
  content, and table pagination follows the amber application theme.
- Composition Sankey diagrams render their data after switching from bar
  charts.
- Gene-expression detail and summary panels now follow the active gene mode
  and cell selection, including consistent RGB violin colours.

# CerebroNexus 4.4.1

## Viewer

- Ordinary data tables escape HTML content by default, including the gene ID
  conversion table.
- Gene-set selection uses the public `msigdbr` API and caches only compact
  catalogues and resolved gene lists across Viewer sessions.
- Unsafe server-side PDF export controls were removed; compatible plots use
  browser-side PNG downloads from the plot toolbar. Portable views also offer
  PNG download through Share view.

# CerebroNexus 4.4.0

## Viewer

- Generated Viewers can bundle private CSV, TSV and Excel workbooks as lazy
  Extra material tables with optional display names for workbook sheets;
  formula-like cells and column names are neutralized before export.
- `createShinyApp()` now applies nested per-dataset colour palettes and rejects
  flat vectors or invalid colour values that generated Viewers cannot interpret.
- Generated Viewers can open on a configured initial page, including pages that
  are available only for the loaded dataset, without shifting historical
  positional arguments.
- Closed Viewers cap request bodies at 6 MiB, while open Viewers retain their
  configured upload limit.
- Manual colour choices remain scoped to the dataset where they were made.

# CerebroNexus 4.3.6

## Viewer

- Linked and specialist views can be downloaded as validated portable JSON and
  opened in another compatible Cerebro session while preserving panels,
  filters, viewports and selections.

# CerebroNexus 4.3.5

## Viewer

- Projection, Spatial, Trekker, expression, trajectory and repertoire pages
  now share the coordinated Canvas renderer and consistent selection controls.
- Generated Viewers preserve legacy Spatial image settings and row-name-only
  cell identities throughout linked selections and cell details.
- Linked views combine projections, Spatial sections, Trekker and clonal
  layouts in one coordinated workspace with shared selection, colouring,
  filtering and cell details.

# CerebroNexus 4.3.4

## Viewer

- Viewer cache messages identify CRB files by basename without logging their
  absolute server paths.

# CerebroNexus 4.3.3

## Viewer

- Generated Viewers now disable user data uploads by default. Set
  `show_upload_ui = TRUE` in `createShinyApp()` to opt in. Closed Viewers also
  ignore upload input submitted outside the rendered UI.

# CerebroNexus 4.3.2

## Viewer

- Generated Viewers decrypt hashed credentials into memory and no longer
  require write access to authentication databases at runtime. Account and
  password changes remain administrator-managed through rebuilt deployments.

# CerebroNexus 4.3.1

## Viewer

- Generated Viewers no longer require write access to authentication databases
  at runtime. Read-only deployments can update accounts or passwords in the
  private source database and deploy the change through a rebuilt Viewer.

# CerebroNexus 4.3.0

## Data and conversion

- Spatial backgrounds now use the public hierarchy `dataset -> spatial entry ->
  image label` in `createShinyApp()`, while conversion starts at `spatial entry
  -> image label`. A spatial entry is a Seurat `Images()` name (for example a
  Visium slice, Xenium/MERFISH FOV, or Slide-seq puck), not a required donor
  field. Each entry may contain multiple arbitrarily named embedded and external
  PNG/JPEG/SVG backgrounds, or remain coordinates-only. Optional per-image
  bounds and display settings use the same stable keys; ambiguous legacy
  dataset-to-path calls now fail instead of guessing a spatial target.
- Existing pre-spatial `Cerebro_v1.3` files remain bundleable as coordinate-only
  datasets. Legacy per-dataset `spatial_images` vectors with one unambiguous
  spatial entry are migrated to separately labelled images; calls with zero or
  multiple spatial entries still fail rather than guessing.

# CerebroNexus 4.2.0

## Breaking changes

- The public R6 data-class constructor is now `Cerebro$new()`. The
  version-suffixed constructor was removed; existing `.crb` files remain
  readable and all bundled examples have been reserialized with the new class.

# CerebroNexus 4.1.0

## Viewer

- `createShinyApp()` can optionally protect a generated Viewer with an existing
  encrypted shinymanager SQLite database and an environment-variable key. The
  encrypted database is copied into the private app bundle; its passphrase and
  plaintext login passwords are not. Apps remain public when `auth` is omitted.
- Authenticated Viewers use a responsive CerebroNexus login page with accessible
  controls and mobile-friendly spacing.
- Viewer sessions now close server-side on logout or authentication timeout,
  and forced-password-change pages cannot start the protected Viewer server.
- Authentication preflight validates the complete shinymanager database,
  requires a non-trivial database passphrase, and verifies private POSIX modes.

# CerebroNexus 4.0

## Breaking changes

- `launchCerebro()` is now the single application launcher. The obsolete
  version selector and deprecated version-specific launch exports were removed
  because CerebroNexus ships one Viewer implementation.

## Internal

- Viewer runtime sources now live under `inst/viewer/`, and bundled examples
  live under `inst/extdata/examples/`. Removing the historical Viewer version
  from internal paths does not change the application or data formats.

# CerebroNexus 3.2.0

## Documentation

- **Draft article: "Expression backend benchmark".** Introduces a protocol for comparing `embedded`, `bpcells`, and `h5` on two real public million-cell matrices. It reports independent-process medians and ranges, distinguishes a fresh-process first query from uncontrolled cold-disk access, and limits scale conclusions to the recorded host and source/tier points. A complete publication-profile run has not yet been performed on this development head.
- **A complete methodology accompanies the results.** It defines the experimental unit, balanced backend order, expression-density-stratified query panel, run profiles, correctness fingerprints, provenance, failure handling, and interpretation boundaries.

## Internal

- **A reproducible benchmark harness now lives in `tests/bench/`.** It reads public HDF5 cell blocks through the `rhdf5` ROS3 driver, rotates backend order across repeated exports, validates row and block values against the source matrix, and records Git, dependency, host, and SHA-256 source provenance.
- **Benchmark result publication is failure-safe.** Runs are staged and validated before entering an immutable result directory; the `CURRENT` pointer changes last, so an interruption cannot erase the previous evidence.
- **Benchmark plans are checked against the host before bulk transfer.** The harness reports estimated peak memory, R's vector limit, sparse-index capacity, and free-disk budget for every source/tier. Normal comparison profiles exclude deliberate memory-boundary tiers; those are isolated in the explicit `stress` profile.
- `rhdf5` is now listed in `Suggests` for the benchmark harness and its reader contract test.

# CerebroNexus 3.1.0

## Documentation

- A new data-integrity guide explains the shared resolve/validate/stage pattern
  used for layered assays, export replacement, and immune-repertoire identity.

## Export

- `addImmuneRepertoire()` now accepts scRepertoire lists, one `.rds`, explicitly
  named Cell Ranger CSVs, or existing scRepertoire metadata.
  `convertSeuratToCerebro()` delegates to the same API users can call before
  `exportFromSeurat()`. TCR and BCR rows are merged by sample rather than
  leaving duplicate names that hide one receptor type.
- Export now validates one named data.frame per sample, the five required
  scRepertoire columns as one-dimensional row vectors, globally unique non-empty
  barcodes, and barcode overlap with the Seurat cells. Complete mismatch and
  ambiguous identity are errors. Valid partial overlap is normalized before
  storage: orphan rows and samples are removed with a warning, so they cannot
  inflate clone statistics. CSV sample identities must be explicit, and an
  explicit `sample_col` no longer falls back silently when misspelled.
- A valid unified repertoire takes precedence over legacy `tcr_data` and
  `bcr_data`. When only legacy slots exist, they are validated and merged into
  the unified field while remaining available through `getTCR()` / `getBCR()`.
  Existing serialized CRBs must be re-exported to receive this migration.
- CRBs and external H5/BPCells sidecars are staged with owner-only POSIX modes,
  so late validation errors leave an existing export unchanged and replacement
  preserves an existing CRB's mode. An existing sidecar is replaced only when
  the published CRB identifies it as its own backend; otherwise the export stops
  without touching either file. Backend switches remove the previous owned
  sidecar after commit. Ordinary R errors use best-effort rollback. Readers must
  be stopped before replacement; process termination and concurrent writers
  remain outside the transaction guarantee.

# CerebroNexus 3.0.5

## Testing / CI

- **The app tests reuse one Shiny process where booting a fresh one buys
  nothing.** Every `shinytest2` recording started its own app, and starting the
  app cost far more than the assertions did: on a CI runner roughly 88% of the
  suite's wall clock went to cold starts rather than to its ~8,600 assertions.
  Recordings that only navigate the plot tabset and read the DOM now share one
  `AppDriver` per file without changing a single assertion. Local timings
  estimate that this can save about 1.5 minutes per CI run. The
  immune-repertoire file takes this furthest: eleven of its sixteen tests share
  one driver, cutting that file's local runtime from roughly 170 seconds to
  90--120 seconds across measured runs.
- Sharing is applied only where a reused app is still a fair test. These keep
  their own driver deliberately: the `app$expect_values()` snapshots, whose files
  are named after the driver; the scRepertoire lazy-loading contracts and others
  that assert what a pristine app has *not* loaded; tests that read an input's
  initial value; and the one that leaves a modal open. Tests that navigate the
  dashboard sidebar and then read that tab's output keep their own driver where
  the reused output remains suspended and reads back `NULL`.
- Production smoke tests now build each synthetic and real-data app bundle once
  per test file instead of rebuilding identical artifacts for every assertion.
  Consumers remain read-only and browser checks still use independent Shiny
  sessions; locally this reduced the smoke file from about 38 to 29 seconds.

# CerebroNexus 3.0.4

## Export

- **`createShinyApp()` now follows each `.crb` backend descriptor.** H5 files
  and BPCells directories are copied from the recorded portable relative
  location rather than guessed from the current `.crb` name, so renamed data
  files remain portable. Missing sidecars, trailing-slash H5 locations, symbolic
  links, case-folded or parent/child target collisions, duplicate labels or
  data sources that resolve to the same canonical CRB, unsupported serialized
  objects and unsafe multi-dataset overrides now fail during preflight.
  Validation requires the minimum stable runtime API on a locked R6 structure
  without invoking serialized methods, getter, active or lazy bindings;
  `.crb`/`.rds` inputs nevertheless remain trusted serialized R objects, not
  sandboxed content.
- **Configured CRBs now use the exact backend decision validated at build
  time.** `createShinyApp()` derives a versioned per-CRB attachment plan from the
  ordinary `expression_backend` field and the deployment override, then stores
  it in the generated configuration. The standalone runtime consumes that plan
  instead of calling a serialized getter. Direct launches and uploads likewise
  read and validate the ordinary field without invoking the getter; partially
  upgraded objects that contain only the field or only the getter fail closed.
- **Bundle publication now has an explicit private/public boundary and recovery
  protocol.** Raw `.crb`, H5 and BPCells artifacts stay in the non-HTTP
  `private-data/` tree; the historical `data/` name is not reused because a
  still-running older app may retain its former `/data` HTTP mapping. Files
  explicitly supplied through `spatial_images` are copied to `spatial-assets/`,
  read by the server-side renderer and embedded as data URIs; the directory is
  not registered as an HTTP resource. Client-selected backgrounds must match
  the current dataset's configured allowlist and resolve canonically inside
  `spatial-assets/` before the renderer reads them. Each
  canonical target has one atomic build lock covering
  preflight through cleanup. Builds use a private sibling stage, retain the
  existing root mode, fail closed on unreadable destinations, never delete a
  foreign target, restore a previous app after a failed final rename when
  possible, and retain the exact backup path when restoration fails.
  CRBs, sidecars, spatial images and their source-path ancestors must remain
  unchanged during a build. Abrupt process death is not crash-atomic; recovery
  requires verifying and restoring the previous backup before stale stage/lock
  cleanup.
- **Generated app launch settings now fail closed before publication.** Upload
  size, port, host, browser, quiet and display-mode values are strictly
  validated and frozen in a typed configuration rather than interpolated into
  R source. The staged `app.R` is parsed before it can replace an existing app.
  The upload limit now actually applies through
  `shiny.maxRequestSize` for the app lifetime and restores the process option
  when the app stops; previous bundles documented this limit but did not apply
  it.
- **Host-managed matrix overrides are explicit exceptions to self-contained
  bundles.** They must be absolute and serve only one effective CRB consumer.
  Native paths are resolved component by component and rejected inside
  `result_dir`; unresolved filesystem entries, unsafe Windows aliases, and
  device namespaces fail closed. Non-native paths for another host are
  preserved lexically and cannot be compared with the local app tree.
  Overrides are not copied, and absent ordinary targets are not rejected, so
  the deployment host must provide them.
- **The H5 guide now starts with the one-step export workflow.**
  `exportFromSeurat(..., expression_matrix_mode = "h5")` creates the `.crb`
  and its H5 sidecar together. The manual conversion now writes an H5 backend
  descriptor before saving, producing the same portable, self-describing pair.
# CerebroNexus 3.0.3

## Export

- **Split Seurat v5 objects no longer export a single sample.** `split()` names
  an assay's layers `<root>.<level>`, but the old fallback accepted the first
  readable layer and could pair one sample's matrix with every sample's
  metadata. Resolution is now driven by the requested layer: an exact physical
  name remains authoritative, otherwise candidate cell memberships must prove
  one unique complete partition before CerebroNexus joins it on a local copy.
  This works for sample names and arbitrary roots, ignores unrelated overlapping
  layers, protects every custom layer matched by Seurat's own prefix search, and
  reports ambiguous or incomplete covers instead of guessing. Incomplete
  requested-prefix noise is returned as a structured resolution failure, so it
  cannot short-circuit an explicitly enabled, complete compatibility fallback.
- **Every complete-matrix consumer shares the same coverage contract.**
  `exportFromSeurat()`, `convertSeuratToCerebro()`,
  `calculatePercentGenes()`, `getMostExpressedGenes()`,
  `addPercentMtRibo()`, and `performGeneSetEnrichmentAnalysis()` now resolve
  layered assays through one gateway. The resulting matrix must contain exactly
  the object's cells and is reordered once before analysis or storage.
  `embedded`, `h5`, and `bpcells` therefore fail identically on partial data,
  and conversion errors are propagated rather than printed and swallowed.
- **Spatial export reuses the validated expression resolution.** Each image
  intersects coordinates with the already-resolved matrix instead of resolving
  and joining the assay again. Spatial payloads keep the requested and physical
  layer names separately, so a warned `data` to `counts` compatibility fallback
  cannot serialize counts while labelling them as normalized data.
- **A disk-backed source assay says so when it is refused.** Reading a Seurat
  object whose layers are BPCells or DelayedArray matrices is still not
  supported. Every selected partition member is inspected, the refusal names
  the disk-backed layer, shows how to bring every layer into memory, and points
  out that this is unrelated to `expression_matrix_mode`, which controls how
  the exported `.crb` stores its matrix rather than how the source object holds
  it.
- **A new layered-assay vignette documents the full contract.** It includes
  troubleshooting, storage guidance, custom-root examples, and four colour
  diagrams covering the original failure, membership-based partition proof,
  resolver decisions, and public entry points.
- **Prefix protection and partition proof are separate.** Seurat's broad
  `Layers(search = "^root")` result remains the authority for everything
  `JoinLayers()` might consume, but only `<root>.*` layers may prove the
  requested partition. A complete nested custom root such as
  `data.imputed.s1/s2` is semantically ambiguous when `data` is requested and
  now fails closed instead of becoming normalized data silently.
- **Pathological exact-cover search has deterministic resource budgets.**
  Conflict indexing, visited nodes, and recursion depth are bounded
  independently. Highly overlapping prefix noise now stops before exhausting
  memory or R's call stack, and the diagnostic asks the user to rename noise or
  join the intended layers.
  `convertSeuratToCerebro()` also hands its already validated resolution to
  `exportFromSeurat()`, avoiding a second joined matrix and the corresponding
  peak-memory duplication.

# CerebroNexus 3.0.2

## Interface and documentation

- **The wordmark renders identically on every machine.** The sidebar logo was an
  SVG built from `<text>` elements carrying a `font-family` list, so the browser
  substituted whatever font it happened to have and the mark changed width and
  weight from one machine to the next. It is now vector outlines (Fredoka, SIL
  OFL) kept in `inst/shiny/v1.4/www/cerebronexus.svg`, so it no longer depends on
  any installed font. The `Nexus` half also moves from the old Bootstrap blue to
  the amber accent used throughout the rest of the interface.
- **The README documents the analysis modules.** Its feature section previously
  covered only the export API, so Immune repertoire, Spatial, Trekker, HLA & TCR
  Motifs and Trajectory went unmentioned. Each now states what a `.crb` must
  carry for its tab to appear, with a link to the corresponding guide.

# CerebroNexus 3.0.1

## Faster startup

- **Deferred `scRepertoire` loading.** The Immune Repertoire settings render on
  the first flush (they are `suspendWhenHidden = FALSE`), which previously forced
  `scRepertoire` — and, through its imports, ~90 packages and several seconds of
  `lazyLoadDBfetch` — to load at startup even when the tab was never opened.
  Availability is now probed with `system.file()` (a disk-path lookup, no
  namespace load); the namespace is loaded lazily on the first
  scRepertoire-backed plot — self-made plots (Clone Sharing, Definition) and the
  default Clonal UMAP never trigger it. Repertoire figures are unchanged — they
  are still computed by `scRepertoire`.
- **True lazy loading — no background prewarm.** `scRepertoire` is loaded only
  when the first scRepertoire-backed plot is drawn. There is intentionally no
  background prewarm: `later::later()` is cooperative scheduling on Shiny's
  single R thread, so loading the ~90-package tree "in the background" would
  still block the event loop and freeze every session in the process for
  several seconds. The trade-off is explicit and honest — app startup never
  pays for `scRepertoire`, and a repertoire user waits once (several seconds —
  the full namespace load) on their first scRepertoire plot. Because a namespace
  is process-wide, it then stays warm for every session in that R worker (not
  only the one that triggered it — which also means that first load briefly
  blocks the other sessions sharing the process). Measured: startup drops ~50%
  (median 8.2 s → 4.0 s) while the first Abundance plot rises correspondingly
  (1.4 s → 5.2 s), so the two roughly cancel — the cost is moved off startup,
  not removed.
- **Heavy dependencies load on demand.** All dependencies stay mandatory, so a
  standard install gives every feature out of the box; other heavy packages
  (`GSVA`, `biomaRt`, `httr`, `qvalue`, `future.apply`, `pbapply`) are accessed
  via `requireNamespace()` and loaded only when the feature that needs them is
  first used, not at package/app startup. (`scRepertoire` is loaded the same
  way — see above.) Dropped the genuinely unused `ape` and `readr`, and synced
  the nix environment. `viridis` is also no longer a dependency, but that was a
  *substitution*, not removal of dead code: the two `viridis::scale_fill_viridis()`
  calls became `ggplot2::scale_fill_viridis_c()` (the same viridis palette via
  viridisLite). The continuous interpolation differs very slightly — the palette
  midpoint shifts `#21908D` → `#2B9089` — so expression colour maps are
  near-identical but not byte-for-byte.
- **Cached static assets and single projection-engine load.** Static UI assets
  are now cached and the shared projection engine is loaded once rather than per
  tab, reducing repeated work on startup and tab switches.
- **No more Immune Repertoire plot flashing** when switching between the tab's
  sub-tabs (the theme fade-in animation no longer re-runs on already-rendered
  plots).

# CerebroNexus 3.0.0

## Renamed package and application

- Unified the R package, Shiny application, and GitHub repository under the
  `CerebroNexus` name. Install from `mihem/CerebroNexus` and load the package
  with `library(CerebroNexus)`.
- Kept the established Cerebro data model and public API, including `.crb`
  files, `Cerebro`, `Cerebro.options`, `launchCerebro()`, and
  `convertSeuratToCerebro()`.
- Updated the HLA export metadata field to `CerebroNexus_version`.

# Version 2.3.0

## HLA & TCR Motifs

- **New page: HLA & TCR Motifs.** A standalone top-level tab (peer of Immune
  Repertoire) that draws a CDR3 motif network — every unique CDR3 is a node and
  an edge joins two equal-length CDR3s at Hamming distance 1 — alongside
  donor-level HLA context. It appears conditionally, only when the loaded `.crb`
  carries a TRA/TRB chain. Three sub-tabs: **Motif Network** (colour by motif
  cluster, cell type, MHC context, HLA carrier status, or sample of origin),
  **HLA Associations** (descriptive carrier vs. non-carrier overlap — no p-value,
  no restriction claim), and **Data & QC** (coverage, normalized typing, and a
  session-only HLA upload).
- **HLA typing on the data class.** `Cerebro` gained an optional
  `hla_typing` slot with `addHLATyping()` / `getHLATyping()`; the getter is
  backward-compatible with older `.crb` files. Typing accepts a canonical long
  table, a wide `sample` + `HLA-*_1/_2` table, or a named list, and carries
  provenance (`genotyped` / `imputed` / `synthetic` / `unknown`) so a synthetic
  or imputed genotype is never treated as directly typed.
- **Export picks it up automatically.** `exportFromSeurat()` now reads
  `object@misc$hla_typing` (with `object@misc$hla_typing_source_type`), parallel
  to the existing `immune_repertoire` slot.
- **Declared contracts for bulk data.** A `.crb` may declare
  `observation_unit`, `receptor_key`, and `tcr_selection` in `technical_info`, so
  the page states honestly when rows are analysis units rather than cells, when a
  receptor is keyed by V gene + CDR3, and when a carrier contrast is a positive
  control rather than independent evidence.
- **One demo data set.** `demo_hla_tcr_dextramer.crb`: 12,000 real CD8+ T cells,
  every one with a paired αβ clonotype, plus the donors' published HLA
  genotypes, from 10x Genomics' dextramer cohort (Zhang et al., *Sci Adv* 2021,
  CC-BY). The repertoire is antigen-selected, which is what makes its motif
  network legible on measured sequences, where an unselected repertoire gives a
  handful of disconnected dots. Class I only (sorted CD8+), so the Class I ×
  Class II pair scope stays hidden on this demo and appears when a data set
  carries Class II typing plus a lineage column.
  The per-cell `dextramer_*` columns are 10x's **raw binder calls for a
  reagent**, not validated peptide specificity: staining is heavily
  cross-reactive here, and a `restriction_in_genotype` (`yes` / `no` /
  `unknown`) column ships beside them so that is visible in the app rather than
  only in the vignette. `unknown` is not padding: table S1 publishes one HLA-B
  allele for two donors, and absence from an incompletely called locus is not
  evidence of absence. The HLA association contrasts use the published genotypes
  and are therefore not circular — though the repertoire was still captured by a
  reagent panel, so ascertainment and donor/panel confounding remain, which the
  caveat above the tables now states.
- **Three new vignettes.** *"HLA & TCR Motifs: from synthetic data to an
  interactive app"* (single-cell, runnable end to end), *"HLA Associations on
  bulk TCRβ with real donor HLA"* (bring your own bulk cohort, with its
  positive-control caveat), and *"Antigen-selected single-cell TCR"* (the
  shipped demo's full download → `.crb` pipeline).

# Version 2.2.0

## Trekker single-cell spatial mapping

- **New page: Trekker.** A standalone top-level tab (peer of Spatial) for Curio
  Bioscience / Takara Bio Trekker single-cell spatial-mapping output — real single
  nuclei × whole transcriptome, with positions inferred from bead spatial barcodes
  and (usually) no matched histology image. It appears conditionally, only when the
  loaded `.crb` carries a `trekker` slot.
- **Physical space and transcriptome space, linked.** Because every nucleus has
  both a spatial and a UMAP position, the two scatterplots are shown side by side
  and cross-linked: a box- or lasso-select in one pane highlights the same nuclei
  in the other, and hovering a nucleus rings the same cell in both panes so its
  location reads off instantly. A toolbar matching the app's plotly modebar
  (box / lasso select, pan, zoom, reset, download) sits over the panes. The View
  control switches between side-by-side, a single enlarged Spatial-only or
  UMAP-only pane, and a Transition view that animates each nucleus from its UMAP
  position to its physical position. Colour by cell type, cluster, or any
  of the whole-transcriptome genes, and use the **Group filters** panel (the same
  per-grouping pickers as the projection tabs) to restrict the view to selected
  cell types or clusters.
- **Positioning evidence is auditable.** Trekker positions are inferred, so the page
  surfaces the vendor's per-nucleus positioning-evidence images (the bead-barcode
  cloud plus a UMI knee plot) for the sampled nuclei, and a Cell inspector reports
  each nucleus's identity together with the **real** physical-neighbour cell-type
  counts within a chosen radius (not a deconvolution estimate).
- **Colour the physical map by any per-cell value — analysis, not just a view.**
  Beyond cell type / cluster / gene, the page colours by **cross-space metrics**
  computed on the full positioned set — spatial-neighbourhood purity and
  expression-vs-physical neighbourhood concordance (who forms tight anatomical
  domains vs. who is dispersed or infiltrating, with a per-cell-type summary and
  the honest reminder that in a healthy brain low microglial purity is baseline
  tiling, not activation) — and by **any numeric per-cell meta column** the object
  carries (pseudotime, a signature/module score, velocity magnitude, a signaling
  score), so an existing single-cell analysis result gains a physical-space
  projection with no page change. The demo ships a myelination signature score as
  a worked example. Only Trekker can do this: it needs true single-cell identity
  and true physical position for the same nuclei.
- **Canonical coordinates.** The panes use the vendor's Location CSV, the canonical
  coordinate authority. The generic `@images` slot is axis-transposed and the
  `SPATIAL` reduction is y-mirrored relative to it; the vignette documents that
  discrepancy so the tissue is never silently drawn rotated.
- **Honest QC.** Positioning QC is shown in the vendor's own field names (a missing
  metric stays missing); "confidently positioned" is disclosed as including
  vendor-salvaged multi-location nuclei (labelled `vendor_confidently_positioned`);
  values below the vendor's reference range are flagged without adjudicating sample
  usability; and Moran's I is the upstream vendor value, labelled and never mixed
  with Cerebro's own.
- **Data class.** `Cerebro` gained an optional `trekker` slot with
  `addTrekker()` / `getTrekker()`; the getter is backward-compatible with older
  `.crb` files that predate the field.
- **Demo data and vignette.** A real, down-sampled demo `.crb`
  (`demo_trekker.crb`, from the smallest official Trekker bundle: 2,532 nuclei ×
  all 21,374 genes, with positioning-evidence images embedded) and a runnable
  vignette, *"Trekker single-cell spatial mapping: from a vendor bundle to an
  interactive app"*, covering the registration-gated download, the bundle
  contents, and the reproducible build (`data-raw/build_trekker_demo.R`).

# Version 2.1.1

## Robustness and interface

- **Plots fill the viewport.** Projection and other plot panels grow to fit the
  available height through a single shared mechanism, so tall screens no longer
  leave large empty bands.
- **Unified info buttons and tidier styling.** The per-tab info buttons were
  consolidated onto one shared component and assorted inline CSS moved into the
  stylesheet.

## Fixes

- **Spatial axis sliders.** Guard against empty coordinate ranges so the axis
  range sliders no longer emit `Inf`/`-Inf` warnings on data sets without
  spatial coordinates.

## Testing / CI

- Raise the default shinytest2 `load_timeout` to 60s and wait for
  asynchronously inserted tabs before navigating, de-flaking the app tests on
  slower runners.
- Preserve the last shinytest2 output error when a retry times out, so failures
  report their original cause instead of an unexplained `NULL` value.

# Version 2.1.0

## Projection overhaul, unified interface, and cross-tab selection

- **Shared projection renderer**: the Overview, Gene expression, Trajectory and
  Clonal UMAP scatterplots now share one WebGL renderer instead of per-tab
  copies, so sizing, legend, hover and selection behave consistently across
  tabs. Each projection sizes itself to the available viewport and no longer
  flashes at the wrong size on first paint.
- **Cell selection**: box- and lasso-select persist across parameter changes,
  with a Clear button and a zoom-to-selection toggle on every projection tab.
  Hiding a group in the legend also excludes it from selected-cell counts, and
  the plot toolbar (lasso / box-select / zoom / pan / reset / PNG download) is
  available again.
- **Interactive Clonal Diversity**: the Clonal Diversity plot is now an
  interactive figure — hovering a point shows that group's bootstrap value.
- **Interface**: a lighter "Console" visual language with coloured sidebar
  icons, one warm palette shared by every chart (plotly and ggplot), and a fluid
  projection layout that reclaims the space freed by the removed top bar. A
  floating menu button keeps the sidebar reachable on phone-sized screens.
- **Render feedback**: a parameter change dims the projection while the new
  render is in flight, and the sliders are debounced so dragging no longer fires
  a render per step.
- **Fewer empty tabs**: the Marker genes and Most expressed genes sidebar items
  appear only for datasets that carry them (e.g. hidden for the spatial demos).
- **Fixes**: the spatial histology background is no longer cleared when another
  tab renders; the Clonal UMAP host reveals correctly after faceting is toggled;
  gene-expression multi-panel selection is restored; hidden-group state stays in
  sync with the server across re-renders; and the trajectory projection keeps
  its view on redraw.

# Version 2.0.1

## Robustness, performance, and deprecation cleanup

- **Fixes**: table rendering no longer errors on selected-cell slices whose
  `percent_mt` / `percent_ribo` columns are all `NA`, and the details table
  tolerates the transient `NULL` / `NA` a `materialSwitch` can emit while its UI
  re-renders; the group-centre helper returns an empty result instead of
  crashing when its grouping column is missing.
- **Plot caching**: projection hover-info, the groups and trajectory
  expression-metric violins, the groups composition bar/Sankey plot, and the
  Moran's I score are now cached per dataset (session-scoped, invalidated on
  dataset switch), so switching genes or re-rendering no longer recomputes them.
  The pseudotime plot selects `scattergl` up-front instead of converting the
  whole figure afterwards.
- **Deprecations**: replaced `aes_string()` with the `.data[[ ]]` pronoun and
  wrapped tidy-select group variables in `all_of()`, which also removes the
  per-call warning and roughly halves the composition cross-tabulation on large
  tables.

# Version 2.0.0

## Spatial analysis and overlay improvements

- **Multi-gene co-expression**: a new "Co-expression (RGB)" plot type maps up to
  three genes onto the red / green / blue channels, so each cell's colour blends
  the genes it expresses and spatial co-localisation reads as a mixed hue.
- **Spatial autocorrelation**: ImageFeaturePlot now reports the displayed gene's
  Moran's I — how spatially clustered its expression is (large slides are
  down-sampled for a responsive, stable score).
- **Region outlines**: an opt-in toggle outlines each colour group's spatial
  region with its convex hull.
- **Copy alignment as preset**: after hand-aligning a histology overlay, a button
  emits the matching `spatial_images_*` `Cerebro.options` lines to paste into an
  app so the dataset ships pre-aligned.
- **Honest single-source overlay scale**: the background scale is now applied
  once (a squared-scale bug is fixed), the image is clipped to the plot area so
  it no longer covers the axes, and the default view is evenly framed.
- **Overlay controls UX**: interacting with any Additional-parameters control
  collapses the Main-parameters box, and the Additional panel scrolls internally
  (hidden scrollbar with soft top/bottom fades), so the plot stays visible while
  adjusting Move/Rotate.
- **Fixes**: switching from an image-bearing platform to a bead-only one
  (Slide-seq) no longer leaves a stale tissue image behind, and the embedded-image
  option is offered only for datasets that actually carry one.

## Spatial transcriptomics (interactive tab + histology overlay)

- **Spatial tab**: the interactive Spatial projection is now wired into the app.
  It mounts conditionally (via `insertConditionalTab()`) whenever the loaded
  dataset carries spatial data, with plotly-based coloring, group filters, and
  box/lasso cell selection.
- **Histology background overlay**: `createShinyApp()` gains `spatial_images`
  plus per-dataset `spatial_images_flip_x`, `spatial_images_flip_y`,
  `spatial_images_scale_x`, `spatial_images_scale_y`, and `spatial_plot_rotation`
  parameters. Matched images are copied into the app bundle and shown behind the
  cells, controlled by a **Background image** dropdown and an **Image opacity**
  slider. Unmatched entries are ignored with a warning rather than an error.
- **Bundled demo**: the "Cortex - Spatial (synthetic)" demo pairs fully
  synthetic cortical-depth cell coordinates (illustrative cell-type labels such
  as Excitatory L2/3 … Oligodendrocyte) with a synthetic H&E cortex-section SVG
  whose layer bands align with the cells, so cell types visibly stratify across
  the cortex out of the box. Both the coordinates and the image are synthetic —
  no patient data.
- **Documentation**: added the [spatial analysis guide](https://www.mheming.com/CerebroNexus/articles/spatial_analysis.html).
- **Bundled demo set**: the app now opens on `demo_full_tcr_bcr.crb` (PBMC,
  TCR + BCR + trajectory) plus four real spatial sections (Visium, Slide-seq v2,
  MERFISH, Xenium), so the dataset switcher spans immune-repertoire, trajectory,
  and spatial content. The two narrower PBMC subsets (`demo_healthy_t.crb`,
  `demo_bcell_rich.crb`) are no longer shipped — the Full set is their superset;
  `data-raw/build_ir_demos.R` can still rebuild them for a multi-sample demo.

## Spatial transcriptomics (backend)

- **Spatial data layer**: the `Cerebro` class gains a `spatial` field with
  `addSpatialData()`, `getSpatialData()`, and `availableSpatial()` accessors.
- **Export support**: `exportFromSeurat()` now extracts spatial coordinates and
  expression from Seurat v5 image slots (Visium / Xenium / FOV) via the internal
  `.getSpatialData()` helper, storing them per image in the exported `.crb`.
- **Utility wrappers**: added `availableSpatial()`, `getSpatialData()`, and
  `serverSideGeneSelector()` in the Shiny utility layer.
- **Demo dataset**: bundled a synthetic Xenium spatial demo
  (`demo_spatial.crb`, 1,000 cells) as a fifth demo dataset.

# Version 1.7.8

## Trajectory tab

- **Trajectory module**: restores the pseudotime trajectory explorer from the
  original v1.3 implementation (projection coloured by state/pseudotime, states by
  group, expression metrics along pseudotime, per-state gene/transcript counts).
  The code is Roman Hillje's original implementation, restructured into the
  v1.4 sub-file layout with no functional change.
- **Conditional tab**: the Trajectory tab is inserted dynamically
  (`insertConditionalTab`) only for data sets whose `.crb` carries trajectory
  data — the same content-driven sidebar mechanism used by the Immune
  Repertoire and Extra material tabs.
- **Demo data**: the monocle2 pseudotime trajectory is now bundled inside the
  `demo_full_tcr_bcr.crb` demo (computed on its B-cell subset) instead of a
  separate `demo_trajectory.crb`, so one demo shows TCR + BCR + trajectory. The
  trajectory is reproducible via `data-raw/build_trajectory_demo.R`.

# Version 1.7.7

## Multiple data sets (multi-crb)

- **Dataset switcher**: `createShinyApp()` now accepts a named vector of several
  `.crb` files and renders a "Select dataset:" dropdown in the sidebar, letting
  users move between data sets without restarting the app. Single-file usage is
  unchanged and shows no switcher. By default the smallest file is loaded first
  (`crb_pick_smallest_file`, default `TRUE`).
- **URL selection**: a data set can be opened directly via the URL, matched by
  the name given in `cerebro_data` or by file basename — either as a query
  string (`?dataset=TCR`) or as the last path segment (`/TCR`).
- **Demo data sets**: three genuinely distinct demo `.crb` files ship in
  `inst/extdata/v1.4/` — `demo_full_tcr_bcr.crb` (all cells, TCR + BCR),
  `demo_healthy_t.crb` (T + monocytes, TCR) and `demo_bcell_rich.crb` (B-cell
  rich, BCR). They differ in cell composition, so the UMAP and cell-type mix
  change as you switch, and clonotypes are assigned by lineage (TCR to T cells,
  BCR to B cells) rather than at random. Group-level analyses (marker genes,
  most-expressed genes, enriched pathways) are filtered to the cell types kept
  in each subset, so the demos are internally consistent. Built from the public
  10x Genomics `vdj_v1_hs_pbmc3` dataset; see `data-raw/README.md` for the
  reproducible build. The bundled app (`shiny::runApp("inst")`) now opens on
  these three data sets so the switcher is visible out of the box; pass a named
  vector to `createShinyApp()` for your own data (see the [multi-crb article](https://www.mheming.com/CerebroNexus/articles/multi_crb.html)).
  New vignette: *Loading multiple data sets (multi-crb) with a dataset
  switcher*.

## Immune repertoire

- **Clonal UMAP** no longer renders blank when the Immune repertoire tab is
  opened after visiting another tab (e.g. Main). The plotly renderer was gated
  on server-reported plot dimensions, which are not yet available when its
  output element is created on tab switch; plotly sizes itself client-side, so
  that gate was removed.

# Version 1.7.6

## Immune repertoire

- **Clone Sharing tab**: classifies every clonotype (V+J+CDR3 of the active
  chain) as Private (in a single unit), Public within-group, or Public
  cross-group, using a configurable "sharing unit" (any categorical metadata
  column, default `sample`) and the active group column. With no group selected
  it degrades to Private / Shared. Interactive plotly bars with on-bar
  count/percentage labels and a clean hover tooltip (one class per bar, no raw
  aesthetic names).
- **Definition** (clone-definition resolution waterfall) is available but hidden
  from the default tab strip: it is an exploratory check for choosing a
  clone-call resolution rather than a reader-facing figure. Uncomment its
  `tabPanel` to re-enable.

# Version 1.7.5

## Immune repertoire

- **Clonal UMAP**: axes now match the main projection style — `UMAP_1`/`UMAP_2`
  titles removed, with boxed/mirrored axes (showline + mirror) and autorange,
  so the Clonal UMAP sits visually consistent with the main projection tab.

# Version 1.7.4

## Immune repertoire

- **Clonal UMAP**: new first tab overlaying clone-expansion level
  (Single/Small/Medium/Large/Hyperexpanded) on the existing cell projection,
  reusing the dataset's UMAP/tSNE coordinates. A Receptor selector (TCR/BCR,
  only the classes present in the data) and a Projection selector drive it.
  A "Show all cells" option (on by default) draws cells without the selected
  receptor as a grey background, so expanded clones are shown in context.
  Group filters subset which cells appear by any metadata column.
- **Generic display options**: font size and title for every IR plot, plus
  point size and opacity for the scatter-type plots (Clonal UMAP, Scatter),
  in an "Additional parameters" box. Changing them re-renders the plot.
- **Reworked layout**: the immune repertoire page now uses the same
  left-parameters / right-visualization layout as the main projection tab, with
  Main parameters, Additional parameters, and Group filters boxes on the left.
- **Parameter help**: the info button on each parameter box opens a dialog
  explaining, in plain language, exactly the controls shown on the current tab.
- Clone call is no longer shown on the Clonal UMAP tab, where it only adds
  noise.
- **More scRepertoire parameters wired up**: a generic "Order groups" control
  (Default / Alphanumeric) now reaches every plot whose scRepertoire function
  accepts `order.by`, and clonalHomeostasis gains a "Clone size thresholds"
  control (`cloneSize`). Both previously had no UI and were never passed.
- **CDR3 length is now faceted, not overlaid.** The Length tab previously
  passed `group.by` straight to `scRepertoire::clonalLength`, which draws every
  group as coloured bars in a single panel. It now takes that function's export
  table and redraws it with `facet_wrap`, so each group (sample, or the chosen
  metadata column's levels) gets its own length-distribution panel on a shared
  axis — "Group results by: sample" produces one plot per sample instead of a
  single mixed plot.
- **Grouping unified on a single control.** The separate "Comparison units"
  selector has been removed from every tab: it re-split the repertoire list,
  which only duplicated — with a narrower, sample-only column set — what
  scRepertoire's own `group.by` already does (it rbinds the list and re-splits
  on the chosen column). Comparison units are now defined solely by "Group
  results by" ("Compare by" on Scatter / Compare / Paired Scatter): None
  compares the loaded samples; a metadata column compares that column's levels.
  This removes the case where setting one control had no visible effect because
  the other already expressed the same split.
- **Unified plot heights**: the immune repertoire tabs now share a single plot
  height (`ir_fill_plot` / `ir_fill_wrap` helpers) instead of repeating a
  per-tab pixel value.

# Version 1.7.3

## Immune repertoire

- **Immune repertoire**: new conditional tab for TCR/BCR clonotype analysis with 19
  visualization methods driven by `scRepertoire`, covering clonal abundance, diversity,
  homeostasis, CDR3 length/composition, V(D)J gene usage, k-mer motifs, and cross-sample
  comparison. Each method includes contextual help with biological interpretation guidance.
- **Sample splitting**: a sample-column dropdown lets users re-split the repertoire
  by any shared metadata column; all visualizations recompute against the chosen
  grouping instead of a fixed sample field.
- New utility wrapper: `getImmuneRepertoire()`.
- The bundled `example.crb` now carries real 10x immune-repertoire data
  (`sc5p_v2_hs_PBMC_10k`, 5' gene expression + TCR + BCR from the same
  experiment), so the immune repertoire tab — including TCR, BCR (isotype/SHM),
  and cross-sample comparisons — works out of the box in a single combined
  dataset. (This single 10x donor is randomly partitioned into three demo
  samples so that cross-sample features have data; the sample labels do not
  represent distinct biological donors.)
- Immune repertoire grouping/splitting now works for **any** metadata column
  (sample, condition, cell type, ...): grouping variables are taken from the
  data set's metadata and joined onto the clonotype data by barcode, rather
  than only columns embedded in the IR table.

# Version 1.7.2

## Enhanced modules

- Added a Most expressed genes tab for exploring per-group gene expression
  summaries exported with `.crb` files.
- Added an Enriched pathways tab for browsing pathway enrichment results.
- Added an Extra material tab for exported tables and plots.
- Added utility wrappers for exporting most expressed genes, enriched pathways,
  extra tables, and extra plots.
- Added tests and vignettes covering the new Shiny modules and export helpers.

# Version 1.7.1

This maintenance release cleans up the package surface introduced by the
previous releases and refreshes documentation for the current codebase.

## Maintenance

- Removed unused internal Shiny sidebar/menu helpers and orphaned utility
  wrapper functions.
- Cleaned stale roxygen comments, generated Rd files, README wording, and
  internal comments so they describe the current package from its own
  perspective.
- Updated package metadata and regenerated documentation for the current public
  API.

# Version 1.7.0

## New features

- External HDF5 expression backend, symmetric to the bpcells backend: `exportFromSeurat()` with `expression_matrix_mode = "h5"` writes the matrix via `HDF5Array::writeTENxMatrix()` to a TENx-format `.h5` next to the `.crb`. The runtime attach loads it back as a lazy `HDF5Array::TENxMatrix` seed and transposes via `DelayedArray::t()` (free); the in-memory `dgCMatrix` is never materialised, so RAM stays close to the `.crb` metadata size and attach is effectively instant
- Introduced `createShinyApp()` for bundling a self-contained Shiny app from one or more `.crb` files
- `createShinyApp()` now copies the `<stem>.h5` sibling alongside the `.crb` during app bundling, mirroring the existing `.bpcells/` handling
- Legacy `.crb` files (predating the `expression_backend` field) are auto-tagged as `h5` when the host app sets `Cerebro.options[["expression_matrix_h5"]]`, finally giving `inst/extdata/v1.4/example.h5` a runtime consumer
- `convertSeuratToCerebro()` accepts an in-memory Seurat object alongside the `.rds` path; output basename derives from `experiment_name` when no path is given
- `createShinyApp()` opens a `...` passthrough so callers can forward extra options without signature churn
- `exportFromSeurat()` with `expression_matrix_mode = "bpcells"` now auto-detects losslessly-integer values and calls `BPCells::convert_matrix_type("uint32_t")` before `write_matrix_dir()`, which triggers BPCells's bit-packed integer storage on the typical scRNA-seq counts case. Shrinks the bpcells sibling ~5× on integer counts (e.g. 50k cells × 20k genes: 440 MB raw double → 78 MB bit-packed; PBMC All Samples 38,606 × 147,756: 2.6 GB → 549 MB), and queries get ~1.5-1.7× faster as a side effect (smaller payload to read). Normalised float values (`slot = "data"`/`"scale.data"`) fall back to raw double to avoid silent precision loss

## Bug fixes

- Fixed `exportFromSCE()` projections: `reducedDims()` output is now coerced to `data.frame` before `addProjection()`, matching the Seurat path and clearing a latent runtime error for SCE inputs with non-PCA reductions
- Fixed `.attachExternalExpression` crashing on legacy `.crb` objects that predate the `getExpressionBackend()` method; such objects are now treated as embedded backend and skip the attach step
- Fixed "method not found" errors on the trajectory tab by renaming the corresponding `Cerebro` methods to the names the Shiny server already calls (`getMethodsForTrajectories`, `getNamesOfTrajectories`)
- Fixed gene_expression plot chain freezing on gene picker changes: removed a stale `isolate()` wrapper and a reference to a non-existent `expression_projection_update_button` input; the existing 250 ms debounce on the data-to-plot reactive still throttles bursts

## Testing

- Extended testing
- Added an h5 round-trip test in `test-exportFromSeurat.R` verifying writer/reader bit-identity for the new HDF5 backend, plus an attach-level test asserting the runtime returns a lazy `DelayedMatrix` (not an in-memory `dgCMatrix`)
- Added `tests/README.md` documenting the layout (testthat unit, testthat shinytest2, smoke)

## Dependencies

- `rhdf5` removed from `Suggests`. The h5 backend now goes through `HDF5Array::writeTENxMatrix()` (writer) and `HDF5Array::TENxMatrix()` (lazy reader), which use rhdf5 internally; users no longer need to install or `requireNamespace` rhdf5 directly

## CI/CD

- Switched Nix environment to `fixed-date` to avoid constant rebuilding
- simplified workflow by removing `dev` and `sync-dev`

# Version 1.6.0

## Bug fixes

- Fixed all errors and warnings identified by R CMD CHECK, making the package ready for CRAN submission
- Fixed Seurat v5 API: replaced deprecated slot access (`@counts`, `@data`) with `GetAssayData()` across multiple functions
- Fixed `addPercentMtRibo`, `calculatePercentGenes`, `getMostExpressedGenes`, `performGeneSetEnrichmentAnalysis`, `getMarkerGenes`, `getEnrichedPathways`, `exportFromSCE`, `exportFromSeurat`
- Fixed GSVA v2.x API compatibility: now uses `gsvaParam()` with version check for backward compatibility
- Fixed `class(x) == "..."` checks replaced with `inherits()` across all relevant functions
- Fixed `require()` replaced with `requireNamespace()` throughout
- Fixed cross-references and examples in documentation

## Testing

- Added unit tests for all core R functions
- Added shinytest2 integration tests for the full Cerebro interface, covering gene expression, group/marker genes, color management, and more
- Tests run in a reproducible Nix environment via GitHub Actions

## CI/CD

- Added Nix-based GitHub Actions workflows for R CMD CHECK, R tests, pkgdown, code style, and automatic `default.nix` updates
- Added `update-nix` workflow: regenerates `default.nix` weekly via `create_env.R` and opens a PR automatically; BPCells commit SHA is now auto-fetched from GitHub
- Added `style` workflow: formats R code via [air](https://github.com/posit-dev/air) on every PR
- Added `sync-dev` workflow: automatically merges master back into dev after every merge to keep branches in sync
- Switched Nix environment to `bleeding-edge` for always up-to-date CRAN packages
- Branch protection rulesets configured for both `master` and `dev` with required status checks and auto-merge

## Documentation

- Added pkgdown site at <https://www.mheming.com/CerebroNexus/> with light/dark/auto theme switch, search, and all vignettes as articles
- Site automatically builds and deploys to GitHub Pages on push to master

# Version 1.5.3

- several bug fixes so that launchCerebro should work again

# Version 1.5.2

- allow plot settings (size, opacity, number of cells to show) to be different in gene expression and overview (useful for large datasets with slow gene expression)

# Version 1.5.1

- remove unused functions in group

# Version 1.5.0

- make compatible with Seuratv5, especially with BPCells Matrix

# Version 1.4.1

- timeout function added. This logs out the user after 600 second of inactivity (can be changed in `shiny_ui.R`). The JS function was taken from https://stackoverflow.com/a/53207050/21417317.
- add option to show up to 1000 cells in `Main`, which is useful for exports.

# Version 1.4.0

This was the first update of the lightweight fork that continued the main functionality after its predecessor was discontinued.

## Major changes

- remove enriched pathways, extra material, most expressed genes and trajectory functions since the goal of this fork is to continue with a lightweight version

## Minor changes

- `Load Data` is renamed to `Data info` and `Overview` to `Main`
- Preferences about WebGL and hover info are now show in the first tab called `Data info`
- more colorful boxes for the sample information
- different icons for tabs `Data info`, `Main`, `Groups` and `Marker Groups`

# Legacy release 1.3.1

Despite the minor version bump, this update contains substantial performance improvements in the Shiny app, specifically in the projections.

## Major changes

- Projections in the "Overview" and "Gene (set) expression" are now updated using the `Plotly.react()` Javascript function instead of redrawn from scratch inside R when changing the input variables. For the user, that means that (1) plots are drawn much quicker and (2) the current zoom/pan settings are maintained when switching plot parameters (coloring variable, point size/opacity, etc).

## Minor changes

- It became possible to define several settings related to the projections shown in the "Overview" and "Gene (set) expression" tabs, including default point size, opacity, sampling percentage, and hover information.
- Hover/tooltip info for cells in projections can be deactivated through a checkbox on the "About" tab. Deactivating hover info increases performance of projections.
- Hover/tooltip info for cells in the gene expression projection no longer contain the gene expression value. This is because preparing the hover info is an expensive computation with little return. As a result of removing the gene expression value, the hover info does not need to be recalculated every time a gene is added to or removed from the list of genes to show expression for. For the same reason, when plotting a trajectory, the state and pseudotime are not added to the hover info either.
- Internally, data for plotting in projections is rearranged, stored in different variables, and the final output is debounced to avoid unnecessary redrawing of the projections on initialization.
- The feature to show expression of multiple genes in separate panels has been matured. Up to 9 genes can be shown in a 3x3 panel matrix but all share the same color scale. While cells can be selected in any of the panels, the expression levels shown in the other UI element, e.g. table of selected cells or expression by group, refers to the mean expression of all selected genes (not just the one the cells were selected in).
- When coloring cells in projections by a categorical variable, e.g. cell type, the dots in the legend are now larger and independent from the selected point size.
- Tables are now rendered server-side to improve performance for large tables.
- Cellular barcodes in tables of selected cells are formatted in monospace font.
- Columns in meta data tables, e.g. table of cells selected in projections, which are identified to contain percentage on a 0-100 scale are changed to a 0-1 scale to prevent non-sensical values such as 500%.
- Add comma to Y axis and hover info in bar chart of selected cells in projection ("Overview" tab).
- It became possible to supply a preloaded `Cerebro` object through the launch configuration, avoiding repeated disk reads in closed-mode hosting.
- Update author info in "About" tab.

## Fixes

- Colors assigned to groups in bar chart of selected cells in projection ("Overview" tab) sometimes did not match those shown in the projection. This only applied to categorical grouping variables that are not registered as grouping variables.
- Update Enrichr API for `getEnrichedPathways()` function. Make it configurable in case of further changes to the API.

# Legacy release 1.3.0

This historical release had a dedicated article; it is no longer part of the current documentation site.

## Major changes

- With data sets becoming more complex, users often have more than just the two grouping variables Cerebro was initially made to work with ('sample' and 'cluster'). To provide a more generalized interface, users can now specify multiple grouping variables (or a single one). Consequently, the 'Samples' and 'Clusters' tabs in the Cerebro interface have been replaced by the 'Groups' tab, where users can select one of the available grouping variables (with the same content as before). This can be useful when you cluster the cells with different methods/settings or have additional grouping variables, such as treatments, and want to provide the Cerebro user with both results.
- Data loaded into Cerebro is now stored in a dedicated class: `Cerebro`.
- This historical data-structure change required matching releases of the original exporter and viewer.
- Removed support for Seurat objects before v3.0. Users could update a Seurat object with `Seurat::UpdateSeuratObject()` before export.
- The "Gene expression" and "Gene set expression" tabs have been merged into the new "Gene (set) expression)" which gives you access to both.
- The new "Extra material" tab allows you to export additional material related to the data set that you want to share with others. At the moment, only tables and plots (from ggplot2) are supported, but support for other types of content can be added upon user request in the future.

## New features

- It is now possible to export single cell data stored in `SingleCellExperiment` (SCE) objects.
- Gene (set) expression can now also be visualized in trajectories (generated by Monocle 2).
- `NA` values for cell assignment to one of the specified grouping variables will be replaced by `N/A` and put into a separate group ("N/A") when exporting the data.

# Legacy release 1.2.2

## Fixes

- The title in the browser tab now correctly says "Cerebro" instead of containing some HTML code.
- Cluster trees should now be displayed correctly.
- `getEnrichedPathways()` no longer results in an error when marker genes are present but no database returns any enriched pathways, e.g. because there are too few marker genes. Thanks to @turkeyri for pointing it out and suggesting a solution!

# Legacy release 1.2.1

## New features

- It is now possible to select cells in the dimensional reduction plots ('Overview', 'Gene expression', and 'Gene set expression' tabs) and retrieve additional info for them. For example, users can get tables of meta data or expression values and save them as a file for further analysis. Also, gene expression can be shown in the selected vs. non-selected cells.

## Minor changes

- Scales for expression levels by sample and cluster in "Gene expression" and "Gene set expression" tabs are now set to be from 0 to 1.2 times the highest value. This is to limit the violin plots which cannot be trimmed to the actual data range and will extend beyond, giving a false impression of negative values existing in the data.
- Hover info in expression by gene plot in "Gene expression" and "Gene set expression" tabs now show both the gene name and the mean expression value instead of just the gene name.

# Legacy release 1.2.0

## New features

- New button for composition plots (e.g. samples by clusters or cell cycle) that allows to choose whether to scale by actual cell count (default) or percentage.
- New button for composition plots that allows to show/hide the respective table of numbers behind them.
- New tab "Color management": Users can now change the color assigned to each sample/cluster.
- "Gene expression" and "Gene set expression" panels: Users can now pick from a set of color scales and adjust the color range.
- The gene selection box in the "Gene expression" panel will now allow to view available genes and select them by clicking. It is not necessary anymore to hit Enter or Space to update the plot, this will be done automatically after providing new input.
- It is now possible to export assays other than `RNA` through the `assay` parameter in relevant functions.
- Launch old Cerebro interfaces through `version` parameter in `launchCerebro()`.
- A vignette was added to explain the original export functions.

## Minor changes

- Add citation info.
- Composition tables (e.g. samples by clusters or cell cycle) are now calculated in the Shiny app rather than being expected to be present in the `.crb` file.
- Fix log message in `exportFromSeurat()` when extracting trajectories.
- The gene set selection box in the "Gene set expression" tab will not crash anymore when typing a sequence of letters that doesn't match any gene set names.
- Remove dependency on pre-assigned colors in the `.crb` file. If no colors have been assigned to samples and clusters when loading a data set, they will be assigned then.
- Update examples of functions and include mini-Seurat object and example gene set (GMT file) to run the examples.
- Modify pre-loaded data set in Cerebro interface to contain more data.
- When attempting to download genes in GO term "cell surface" in the `getMarkerGenes()` function, it tries at max. 3 times to contact the biomaRt server and continues without if all attempts failed. Sometimes the server does not respond which gave an error in previous versions of the function.
- Plenty of changes to meet Bioconductor guidelines (character count per line, replace `.` in dplyr pipes with `rlang::.data`, etc.).
- Reduce package size by compressing reference files, e.g. gene name/ID conversion tables.

# Legacy release 1.1.0

- Release along with manuscript revision.

## New features

- New function `extractMonocleTrajectory()`: Users can extract data from trajectories calculated with Monocle v2.
- New tab "Trajectories": Allows visualization of trajectories calculated with Monocle v2.

# Legacy release 1.0.0

- Public release along with manuscript submission to bioRxiv.
