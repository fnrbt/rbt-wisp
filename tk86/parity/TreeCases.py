"""Default X11 ttk treeview: keyed hierarchy, heading/field states, viewport."""
CASES = [
    ("tree_closed", "tree-closed", 0, 0, 0, 0, 0, 0),
    ("tree_open", "tree-open", 0, 0, 0, 0, 0, 0),
    ("tree_selected", "tree-open", 0, 0, 0, 0, 1, 0),
    ("tree_focus", "tree-open", 0, 0, 1, 0, 1, 0),
    ("tree_disabled", "tree-open", 0, 0, 0, 1, 1, 0),
    ("tree_scrolled", "tree-scrolled", 0, 0, 0, 0, 0, 0),
    ("tree_resized", "tree-resized", 0, 0, 0, 0, 0, 0),
    ("tree_heading_pressed", "tree-open", 0, 1, 0, 0, 0, 0),
]
