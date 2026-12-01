# Returns the native window holding the pixels (menus are not packable children).
proc menusFixture {kind selected} {
    set font {{DejaVu Sans} -12}
    if {$kind eq "menus-bar"} {
        toplevel .w
        wm overrideredirect .w 1
        wm geometry .w 180x80+200+320
        menu .w.m -tearoff 0 -font $font
        menu .w.m.file -tearoff 0 -font $font
        menu .w.m.edit -tearoff 0 -font $font
        .w.m.file add command -label Alpha
        .w.m.edit add command -label Beta
        .w.m add cascade -label File -underline 0 -menu .w.m.file
        .w.m add cascade -label Edit -underline 0 -menu .w.m.edit
        .w configure -menu .w.m
        update
        foreach child [winfo children .w] {
            if {[winfo class $child] eq "Menu" && [winfo ismapped $child]} {
                wm geometry .w "[winfo reqwidth $child]x80+200+320"
                update
                return $child
            }
        }
        error "Tk did not map an attached menubar clone"
    }
    menu .w -tearoff 0 -font $font
    menu .w.sub -tearoff 0 -font $font
    .w.sub add command -label Leaf
    .w add command -label Alpha -accelerator Ctrl+A -underline 0
    set ::menusParityChecked $selected
    .w add checkbutton -label Checked -variable ::menusParityChecked
    .w add separator
    .w add command -label Unavailable -state disabled
    .w add cascade -label Nested -menu .w.sub
    .w post 200 320
    update
    if {$kind eq "menus-active-popup"} {
        .w activate 0
        update idletasks
    }
    return .w
}
