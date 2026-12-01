proc editorFixture {w kind selection} {
    set font {{DejaVu Sans} -12}
    if {$kind eq "editor-query"} {
        entry $w -font $font -width 20 -insertofftime 0
        $w insert 0 {library:brief}
        $w icursor end
        if {$selection} {$w selection range 8 end}
    } elseif {$kind eq "editor-notebook"} {
        set oldTheme [ttk::style theme use]
        ttk::style theme use classic
        ttk::style configure TNotebook.Tab -font $font
        ttk::notebook $w
        bind $w <Destroy> [list ttk::style theme use $oldTheme]
        foreach name {General Privacy} {
            set child $w.[string tolower $name]
            frame $child -width 200 -height 12 -background white
            $w add $child -text $name
        }
    } else {
        text $w -font $font -width 14 -height 4 -insertofftime 0
        if {$kind eq "editor-text"} {
            $w insert 1.0 "Draft\nmore text"
        } else {
            $w insert 1.0 "Wrapping a longer paragraph.\n\tIndented"
        }
        if {$selection} {
            $w tag add sel 1.1 2.2
            $w mark set insert 2.2
        } else {
            $w mark set insert 1.0
        }
    }
}
