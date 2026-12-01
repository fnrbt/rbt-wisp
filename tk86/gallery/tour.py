"""Storyboard for the fixed-size native gallery. Every action is ordinary X11 input."""
from time import sleep


def perform(p, chapter):
    chapter('PDF workspace  |  A real five-page PDF, parsed and rendered by Rbt.Pdf')
    sleep(1.9)
    p.click(100,398)                   # second page thumbnail
    sleep(.8)
    p.click(85,202)                    # an outline entry
    p.drag(249,335,198,335)            # widen the document viewport
    p.move(740,458); p.run('click','--repeat',3,5)
    sleep(.9)

    chapter('Office  |  Edit print settings and watch the page preview respond')
    p.click(225,80)
    sleep(.8)
    p.click(191,192)                   # paper sizes
    sleep(1.8); p.key('Down','Return')
    p.click(238,223)                   # landscape
    p.click(152,249); p.key('ctrl+a'); p.type('18'); p.key('Return')
    p.click(217,282); p.key('Up','Return')  # choose a zoom preset
    p.click(152,282); p.key('ctrl+a'); p.type('70')  # enter custom zoom
    p.click(57,340)                    # apply
    sleep(1.)

    chapter('Notebook  |  Submit a location, edit the document, and switch tabs')
    p.click(370,80)
    sleep(.65)
    p.click(65,165)                    # Location selects the address
    p.type('library:minutes'); p.key('Return')
    sleep(.8)
    p.click(325,274); p.key('ctrl+End','Return'); p.type('Reviewed for publication.')
    sleep(.8)
    p.click(189,131)                   # Preferences
    sleep(.8); p.click(74,131)          # return to the retained editor
    sleep(.7)

    chapter('Shell commands  |  Right-click the page, insert a review marker, then save')
    p.click(525,80); sleep(.65)
    p.click(510,305,3)
    sleep(.8)
    p.key('Down','Down','Return'); sleep(.7)
    p.key('ctrl+s'); sleep(.7)

    chapter('Menus and dialogs  |  Navigate a cascade and rename the document')
    p.key('F10'); sleep(.4); p.key('Right'); sleep(.45)
    p.key('Down','Return'); sleep(.7)
    p.click(31,124)                    # File -> Save as, skipping disabled items
    p.key('End','Return'); sleep(.7)
    p.key('ctrl+a'); p.type('Review edition'); p.key('Return')
    p.move(853,455); sleep(1.4)

    chapter('Files  |  Browse a real directory and open the meeting minutes')
    p.click(665,80); p.click(49,133)
    sleep(.8); p.key('Down','Down','Down'); sleep(.6); p.key('Return')
    sleep(.8)
    chapter('Save as  |  Write a separate copy without changing the original')
    p.click(116,133); sleep(.5)
    p.key('Tab','ctrl+a'); p.type('Review copy.txt'); p.key('Return')
    sleep(.8)

    chapter('Treeview  |  Review a nested item and keep its selection when pages reorder')
    p.click(817,80); sleep(.7)
    p.click(123,226); p.key('Home','Down','Return'); sleep(1.)
    p.click(530,183); sleep(.7)
    p.move(854,470); sleep(.8)
