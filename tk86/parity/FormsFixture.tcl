# Independent reference: each fixture is an actual classic Tk widget, never a canvas drawing.
proc formsFixture {kind selected} {
    set font {{DejaVu Sans} -12}
    switch -- $kind {
        forms-radio {
            set ::orientation [expr {$selected ? "landscape" : "portrait"}]
            radiobutton .w -text Landscape -font $font -variable ::orientation -value landscape
        }
        forms-select {
            set ::paper Letter
            set menu [tk_optionMenu .w ::paper A4 Letter Legal]
            .w configure -width 10 -font $font
            $menu configure -font $font
        }
        forms-spin {
            spinbox .w -width 5 -from 1 -to 99 -increment 1 -font $font -insertofftime 0
            .w set 12
            .w icursor end
            if {$selected} {.w selection element buttonup}
        }
        forms-scale {
            scale .w -orient horizontal -from 0 -to 100 -resolution 1 -length 150 -showvalue 0 -font $font
            .w set [expr {$selected ? 100 : 25}]
        }
        forms-color {
            frame .w -width 48 -height 22 -background #397aaf -borderwidth 1 -relief raised \
                -highlightthickness 1 -highlightcolor black -highlightbackground #d9d9d9
        }
        default {error "unknown forms control: $kind"}
    }
}
