# Linked views selections

Open **Selection Builder** to match all or any of up to 32 conditions. Conditions and complements use the full cell universe, including cells hidden by plot filters. Only mapped cells appear in each plot. A zero-match result leaves the previous selection unchanged and displays a message.

* **Manual** saves a fixed copy of the current selection, including a lasso or rectangle drawn in any linked panel.
* **Conditions** compares a metadata column or a gene to a literal value. Metadata names and gene symbols must match exactly. Numeric comparisons use the underlying values, before colour clipping or quantisation. Gene values use the same expression backend as Linked views. A zero is not proof of biological absence. Missing metadata matches neither equality nor inequality.
* **Set operations** computes intersection, union, A minus B, or the complement of A. Either operand can be the current selection, an author preset or an earlier snapshot. Apply intermediate selections to compose nested logic.
* **Saved selections** applies named snapshots, shows editable copies of rules, deletes local entries and imports or exports JSON. Rule snapshots retain the definition. Set operations store their resulting membership and a description, without depending on the continued existence of their operands.

Hover over a personal shortcut or focus it with the keyboard to reveal the round × button. On touch screens this button stays visible. Deleting a shortcut keeps the current plot selection intact. Choose **Undo** within nine seconds to restore it. Author presets are read-only.

Local entries are stored in IndexedDB for the current browser profile and origin, including the port. Before moving to another computer, port or profile, export JSON. Import it into the same dataset release in the other Viewer. Dataset identity, cell count and cell order must match, including the pack fingerprint when present. Duplicate names are rejected. The selection file contains membership, names and rule values. Treat it as data when deciding who can receive it. The toolbar's existing Share action is still for the current view.

## Author presets

Before saving the Cerebro object and building its Viewer Pack, set the following optional parameter. Use unique names of 1–80 characters. Presets are read-only in the Viewer, evaluated on demand and cached in the open workspace. Users can inspect a rule and save an edited copy.

```r
obj$addParameters("linked_selections", list(
  list(
    name = "High coverage T cells",
    rule = list(
      mode = "all",
      terms = list(
        list(kind = "meta", field = "cell_type", op = "==", value = "T"),
        list(kind = "meta", field = "nGene", op = ">=", value = "1000"),
        list(kind = "gene", field = "CD3D", op = ">", value = "0")
      )
    )
  )
))
```

Use strings for all values. Allowed modes are `all` and `any`. Allowed operators are `==`, `!=`, `<`, `<=`, `>` and `>=`. Categorical metadata supports the first two. No R code is executed from a rule. The [Slide-tags example](../datasets/slide_tags_melanoma.R) shows the complete build path.
