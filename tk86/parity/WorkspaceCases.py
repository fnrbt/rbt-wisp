"""Classic X11 listbox and scrollbar reference cases."""
CASES = [
    ("workspace_list_normal", "workspace-list", 0, 0, 0, 0, 0, 0),
    ("workspace_list_selected", "workspace-list", 0, 0, 0, 0, 1, 0),
    ("workspace_list_focus", "workspace-list", 0, 0, 1, 0, 1, 0),
    ("workspace_list_disabled", "workspace-list", 0, 0, 0, 1, 1, 0),
    ("workspace_scroll_vertical", "workspace-vscroll", 0, 0, 0, 0, 0, 0),
    ("workspace_scroll_horizontal", "workspace-hscroll", 0, 0, 0, 0, 0, 0),
    ("workspace_scroll_vertical_long", "workspace-vscroll-long", 0, 0, 0, 0, 0, 0),
    ("workspace_scroll_horizontal_long", "workspace-hscroll-long", 0, 0, 0, 0, 0, 0),
]
