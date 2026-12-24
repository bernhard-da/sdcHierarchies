## Using the app

The app creates and modifies nested hierarchies.

### Starting the app

* `hier_app(codes)` — a character vector of codes: the app opens in the
  **create view**, where the hierarchy is computed from the codes.
* `hier_app(x)` — an existing hierarchy object: the app opens in the
  **modify view** with the imported hierarchy.
* `hier_app()` — an empty hierarchy: the tree is built by hand in the
  **modify view**.

Trivial examples:

```r
# codes: the hierarchy is computed in the create view
hier_app(c("11", "12", "21", "22", "23", "31", "32"))

# an existing hierarchy: the app opens in the modify view
h <- hier_create(root = "Total", nodes = c("a", "b", "c"))
hier_app(x = h)

# no input: the tree is built by hand
hier_app()
```

The call blocks until the app is closed; the object that the Export tab
returns is handed back to the R call that started the app (see below).

(For further information, see `?hier_app`.)

### The two views

* **Create view**: specify how the levels are built (by length or by
  end position) and whether the overall total is part of the codes;
  "Create a hierarchy" then computes the hierarchy and switches to
  the modify view automatically; "Reset hierarchy" returns to the
  create view. (For further information, see `?hier_compute`.)
* **Modify view**: add, delete or rename nodes, or rearrange the tree
  by drag & drop; "Undo last action" reverts the last change. (For
  further information, see `?hier_add`, `?hier_delete` and
  `?hier_rename`.)

### Interacting with the tree widget

* Clicking a node in the tree does not select it — clicks only expand
  and collapse it. The node you work with is picked in the sidebar:
  the **Delete a Node**, **Rename a Node** and **Show Node Info**
  modes each show a node selector there.
* The **What do you want to do?** radio buttons choose the mode:
  **Add a Node**, **Delete a Node**, **Rename a Node** and
  **Show Node Info**. In every mode but "Show Node Info" the output
  pane next to the tree mirrors the whole tree as text; in "Show Node
  Info" it shows information about the selected node instead.
* The open/closed states of the nodes survive the tree being
  updated, the root included. Because the states are remembered by
  name, a node that has been renamed or dragged to a new parent is no
  longer recognised and is shown collapsed.

### Show Node Info

Choosing **Show Node Info** shows a node selector in the sidebar; the
selection is reset whenever the tree changes. The output pane then
lists the properties of the selected node, computed by `hier_info()`:
its name, level, whether it is the root or a leaf, its siblings,
children and parent, the codes contributing to it, and whether it is a
"bogus" code — the only child of its parent. Bogus codes carry no
information of their own and are collapsed by
`hier_convert(as = "sdc")` and `hier_grid()`. (For further
information, see `?hier_info`, `?hier_convert` and `?hier_grid`.)

### The Code and Export tabs

The **Code** tab shows the R code that rebuilds the hierarchy:
**Download code** saves it into an R-script, **Copy code** copies it
to the clipboard. Both tabs are available from the start, even while
the hierarchy is still empty.

The **Export** tab exports the hierarchy, in the format picked there:

* **File** mode: the download button writes the hierarchy to disk.
* **R-object** mode: **Export & close app** closes the app and returns
  the converted hierarchy to the `hier_app()` call that started it. A
  dialog opens first, naming the object that will be returned. Assign
  the call (`res <- hier_app(...)`) to keep the object; without
  assignment it is printed to the console and stays available as
  `.Last.value`.

(For further information, see `?hier_convert`, `?hier_export` and
`?hier_import`.)

### "Start over" vs. "Reset hierarchy"

Both buttons reset the app, but they keep different things:

* **Reset hierarchy** (modify view) drops the hierarchy but keeps the
  codes the app was started with, so the hierarchy can be computed
  anew with other parameters. It is only shown while there are codes
  to keep: it is hidden when the app was started from an existing
  hierarchy and disappears after **Start over**.
* **Start over** (create and modify view) drops the codes *and* the
  hierarchy and starts with an empty hierarchy, so the tree can be
  built by hand from scratch.
