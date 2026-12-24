// Clicking a node must not select it: the info pane shows the node
// picked in the sidebar (mod_info). jsTree selects a node before it
// fires select_node, so the event cannot be vetoed -- the selection
// is undone here synchronously, before the tree is reported to the
// server, so input$mytree never carries a selection. deselect_all(true)
// suppresses the "changed" event of the deselection.
//
// Bound directly on the widget (jsTree events do not bubble) once the
// page is ready, before Shiny initializes the tree; the widget element
// is not re-created in this app afterwards, so the handler stays for
// the life of the session.
$(function () {
  var bind = function () {
    var $tree = $("#mytree");
    if (!$tree.length || $tree.data("stNoSelBound")) {
      return;
    }
    $tree.data("stNoSelBound", true);
    $tree.on("select_node.jstree.nosel", function () {
      var tree = $.jstree.reference(this);
      if (tree) {
        tree.deselect_all(true);
      }
    });
  };
  bind();
  if (!$("#mytree").length) {
    // unexpected: the widget is not in the DOM yet -- wait for it
    var observer = new MutationObserver(function () {
      if ($("#mytree").length) {
        observer.disconnect();
        bind();
      }
    });
    observer.observe(document.body, { childList: true, subtree: true });
  }
});
