#!/usr/bin/env python3
"""Generate Tk 8.6.17 references. Run under xvfb-run with a 24-bit screen."""
import argparse
import ctypes
import ctypes.util
import os
from pathlib import Path
import subprocess
import sys
from FormsCases import CASES as FORM_CASES
from EditorsCases import CASES as EDITOR_CASES
from WorkspaceCases import CASES as WORKSPACE_CASES
from MenusCases import CASES as MENU_CASES
from TreeCases import CASES as TREE_CASES
from ComboCases import CASES as COMBO_CASES


# Records are also the public input contract for the candidate renderer.
# name kind active pressed focused disabled selected selection
CASES = [
    ("button_normal", "button", 0, 0, 0, 0, 0, 0),
    ("button_active", "button", 1, 0, 0, 0, 0, 0),
    ("button_pressed", "button", 1, 1, 0, 0, 0, 0),
    ("button_disabled", "button", 0, 0, 0, 1, 0, 0),
    ("button_focused", "button", 0, 0, 1, 0, 0, 0),
    ("check_normal", "checkbutton", 0, 0, 0, 0, 0, 0),
    ("check_active", "checkbutton", 1, 0, 0, 0, 0, 0),
    ("check_pressed", "checkbutton", 1, 1, 0, 0, 0, 0),
    ("check_disabled", "checkbutton", 0, 0, 0, 1, 0, 0),
    ("check_focused", "checkbutton", 0, 0, 1, 0, 0, 0),
    ("check_selected", "checkbutton", 0, 0, 0, 0, 1, 0),
    ("check_selected_active", "checkbutton", 1, 0, 0, 0, 1, 0),
    ("check_selected_pressed", "checkbutton", 1, 1, 0, 0, 1, 0),
    ("check_selected_disabled", "checkbutton", 0, 0, 0, 1, 1, 0),
    ("check_selected_focused", "checkbutton", 0, 0, 1, 0, 1, 0),
    ("entry_normal", "entry", 0, 0, 0, 0, 0, 0),
    ("entry_disabled", "entry", 0, 0, 0, 1, 0, 0),
    ("entry_focused", "entry", 0, 0, 1, 0, 0, 0),
    ("entry_selection", "entry", 0, 0, 1, 0, 0, 1),
    ("label_normal", "label", 0, 0, 0, 0, 0, 0),
    ("label_disabled", "label", 0, 0, 0, 1, 0, 0),
    ("label_multiline", "label", 0, 0, 0, 0, 1, 0),
    ("frame_raised", "frame", 0, 0, 0, 0, 0, 0),
    ("frame_sunken", "frame", 0, 0, 0, 0, 1, 0),
    ("progress_empty", "progress", 0, 0, 0, 0, 0, 0),
    ("progress_half", "progress", 0, 0, 0, 0, 1, 0),
] + FORM_CASES + EDITOR_CASES + WORKSPACE_CASES + MENU_CASES + TREE_CASES + COMBO_CASES


def capture_x11(window, width, height):
    lib = ctypes.CDLL(ctypes.util.find_library("X11"))
    lib.XOpenDisplay.argtypes = [ctypes.c_char_p]
    lib.XOpenDisplay.restype = ctypes.c_void_p
    lib.XDefaultScreen.argtypes = [ctypes.c_void_p]
    lib.XDefaultScreen.restype = ctypes.c_int
    lib.XDefaultDepth.argtypes = [ctypes.c_void_p, ctypes.c_int]
    lib.XDefaultDepth.restype = ctypes.c_int
    lib.XGetImage.argtypes = [ctypes.c_void_p, ctypes.c_ulong, ctypes.c_int, ctypes.c_int,
                              ctypes.c_uint, ctypes.c_uint, ctypes.c_ulong, ctypes.c_int]
    lib.XGetImage.restype = ctypes.c_void_p
    lib.XGetPixel.argtypes = [ctypes.c_void_p, ctypes.c_int, ctypes.c_int]
    lib.XGetPixel.restype = ctypes.c_ulong
    lib.XDestroyImage.argtypes = [ctypes.c_void_p]
    lib.XCloseDisplay.argtypes = [ctypes.c_void_p]
    display = lib.XOpenDisplay(None)
    if not display:
        raise RuntimeError("Cannot open DISPLAY; run under xvfb-run")
    try:
        if lib.XDefaultDepth(display, lib.XDefaultScreen(display)) != 24:
            raise RuntimeError("The Xvfb screen must have 24-bit depth")
        # ZPixmap, AllPlanes. The dedicated Xvfb display must be 24-bit TrueColor.
        image = lib.XGetImage(display, window, 0, 0, width, height, ctypes.c_ulong(-1).value, 2)
        if not image:
            raise RuntimeError("XGetImage failed")
        try:
            rgb = bytearray(width * height * 3)
            for y in range(height):
                for x in range(width):
                    pixel = lib.XGetPixel(image, x, y)
                    i = (y * width + x) * 3
                    rgb[i:i + 3] = bytes(((pixel >> 16) & 255, (pixel >> 8) & 255, pixel & 255))
            return rgb
        finally:
            lib.XDestroyImage(image)
    finally:
        lib.XCloseDisplay(display)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path, help="directory for manifest, geometry and PPM files")
    parser.add_argument("--wish", default=os.environ.get("WISH", "wish"), help="Tk 8.6.17 wish executable")
    args = parser.parse_args()
    args.output.mkdir(parents=True, exist_ok=True)
    driver = Path(__file__).with_name("fixture.tcl")
    proc = subprocess.Popen([args.wish, str(driver)], stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                            text=True, bufsize=1)
    geometry = []
    try:
        for case in CASES:
            proc.stdin.write(" ".join(map(str, case)) + "\n")
            proc.stdin.flush()
            response = proc.stdout.readline()
            if not response:
                raise RuntimeError("wish terminated before returning fixture geometry")
            window, req_width, req_height, width, height = (int(v, 0) for v in response.split())
            if (width, height) != (req_width, req_height):
                raise RuntimeError(f"{case[0]}: actual size {width}x{height} differs from requested {req_width}x{req_height}")
            pixels = capture_x11(window, width, height)
            (args.output / (case[0] + ".ppm")).write_bytes(
                f"P6\n{width} {height}\n255\n".encode("ascii") + pixels)
            geometry.append(f"{case[0]} {req_width} {req_height}\n")
    finally:
        proc.stdin.close()
        proc.wait()
    if proc.returncode:
        raise RuntimeError(f"wish exited with status {proc.returncode}")
    (args.output / "manifest.txt").write_text("".join(" ".join(map(str, c)) + "\n" for c in CASES), encoding="ascii")
    (args.output / "geometry.txt").write_text("".join(geometry), encoding="ascii")


if __name__ == "__main__":
    try:
        main()
    except (OSError, RuntimeError, ValueError) as exc:
        print(f"reference generation failed: {exc}", file=sys.stderr)
        sys.exit(1)
