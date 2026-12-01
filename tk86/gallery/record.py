#!/usr/bin/env python3
"""Record the live gallery on a private display. Requires dotnet, ffmpeg, Xvfb and xdotool."""
import argparse
from contextlib import ExitStack
import math
import os
from pathlib import Path
import subprocess as sp
import sys
import tempfile
import time

HERE = Path(__file__).resolve().parent
TITLE = 'Wisp Native Controls'
WIDTH, HEIGHT = 960, 620


def stop(proc):
    if proc.poll() is None:
        proc.terminate()
        try:
            proc.wait(3)
        except sp.TimeoutExpired:
            proc.kill()
            proc.wait()


class Pointer:
    def __init__(self):
        self.x, self.y = 710, 15
        self.run('mousemove', self.x, self.y)

    @staticmethod
    def run(*args):
        sp.run(['xdotool', *map(str, args)], check=True)

    def move(self, x, y):
        ox, oy = self.x, self.y
        steps = min(14, 2 + int(math.hypot(x-ox, y-oy) / 25))
        args = []
        for i in range(1, steps+1):
            t = i / steps
            t = t*t*(3-2*t)
            args.extend(('mousemove', round(ox+(x-ox)*t), round(oy+(y-oy)*t), 'sleep', '.018'))
        self.run(*args)
        self.x, self.y = x, y

    def click(self, x, y, button=1):
        self.move(x,y)
        self.run('mousedown', button, 'sleep', '.13', 'mouseup', button)
        time.sleep(.35)

    def drag(self, x, y, tx, ty):
        self.move(x,y); self.run('mousedown',1); time.sleep(.15)
        self.move(tx,ty); self.run('mouseup',1); time.sleep(.45)

    def key(self, *keys):
        self.run('key', '--clearmodifiers', '--delay', '100', *keys)
        time.sleep(.28)

    def type(self, text):
        self.run('type', '--clearmodifiers', '--delay', '60', text)
        time.sleep(.35)


def timestamp(seconds):
    total = round(seconds*1000)
    return f'{total//3600000:02}:{total//60000%60:02}:{total//1000%60:02},{total%1000:03}'


def record(output, dotnet):
    from tour import perform
    with tempfile.TemporaryDirectory(prefix='wisp-studio-') as work, ExitStack() as cleanup:
        env = os.environ.copy()
        env.pop('WAYLAND_DISPLAY', None)
        log = cleanup.enter_context((Path(work)/'gallery.log').open('w+',encoding='utf-8'))
        # Show real files in the picker without exposing or modifying the operator's documents.
        documents = Path(work)/'Review documents'
        (documents/'Archive').mkdir(parents=True)
        (documents/'Minutes.txt').write_text('Reading room planning group\n\nThe revised floor plan is ready for review.\n')
        (documents/'Checklist.txt').write_text('Review the outline.\nVerify the page order.\n')
        app = sp.Popen([dotnet, str(HERE/'bin/Debug/net10.0/Gallery.dll')], cwd=documents, env=env,
                       stdout=log, stderr=sp.STDOUT)
        cleanup.callback(stop, app)
        deadline = time.monotonic()+12
        while True:
            if app.poll() is not None:
                raise RuntimeError(f'Gallery exited during startup ({app.returncode})')
            windows = sp.run(['xdotool','search','--onlyvisible','--name',f'^{TITLE}$'],capture_output=True,text=True)
            if windows.returncode == 0:
                break
            if time.monotonic() > deadline:
                raise RuntimeError('Gallery window was not mapped')
            time.sleep(.1)
        window = windows.stdout.splitlines()[0]
        Pointer.run('windowmove',window,0,0,'windowfocus',window)
        pointer = Pointer()
        while '[render] 960x620' not in (Path(work)/'gallery.log').read_text():
            if app.poll() is not None or time.monotonic() > deadline:
                raise RuntimeError((Path(work)/'gallery.log').read_text() or 'No gallery frame')
            time.sleep(.1)
        # Capture unsampled, lossless framebuffer frames first. Subtitle timings use
        # the actual interaction clock, not assumed app startup or encoder latency.
        capture = sp.Popen(['ffmpeg','-hide_banner','-loglevel','error','-y','-f','x11grab',
                            '-video_size',f'{WIDTH}x{HEIGHT}','-framerate','20','-draw_mouse','1',
                            '-i',os.environ['DISPLAY']+'+0,0','-c:v','ffv1','-threads','2','capture.mkv'],
                           cwd=work, stdin=sp.PIPE)
        cleanup.callback(stop,capture)
        started = time.monotonic()
        captions = []
        def chapter(text):
            captions.append((time.monotonic()-started, text))
        perform(pointer, chapter)
        time.sleep(.7)
        capture.communicate(b'q\n',timeout=10)
        if capture.returncode or app.poll() is not None:
            raise RuntimeError('Gallery or screen capture failed during the tour')
        report = (Path(work)/'gallery.log').read_text()
        if 'EXCEPTION:' in report:
            raise RuntimeError(report[report.index('EXCEPTION:'):][:3000])
        if (documents/'Review copy.txt').read_bytes() != (documents/'Minutes.txt').read_bytes():
            raise RuntimeError('File picker did not round-trip the meeting minutes')
        total = time.monotonic()-started
        with (Path(work)/'captions.srt').open('w',encoding='utf-8') as f:
            for i,(start,text) in enumerate(captions):
                end = captions[i+1][0] if i+1 < len(captions) else total
                f.write(f'{i+1}\n{timestamp(start)} --> {timestamp(end)}\n{text}\n\n')
        vf = ("pad=iw:ih+48:0:0:color=0x19303e,subtitles=captions.srt:original_size=960x668:"
              "force_style='Fontname=DejaVu Sans,Fontsize=9,MarginV=6,Alignment=2,Outline=0,Shadow=0'")
        sp.run(['ffmpeg','-hide_banner','-loglevel','error','-y','-i','capture.mkv','-vf',vf,
                '-c:v','libx264','-preset','fast','-threads','3','-crf','16','-pix_fmt','yuv420p',
                '-movflags','+faststart',str(output)],cwd=work,check=True)


def main():
    ap=argparse.ArgumentParser(description=__doc__)
    ap.add_argument('output',type=Path,nargs='?',default=HERE/'wisp-shell-controls.mp4')
    ap.add_argument('--private-display',action='store_true',help=argparse.SUPPRESS)
    args=ap.parse_args()
    out=args.output.resolve()
    dotnet=os.environ.get('DOTNET','dotnet')
    if args.private_display:
        record(out,dotnet)
    else:
        sp.run([dotnet,'build',str(HERE/'Gallery.fsproj'),'--nologo','-p:NuGetAudit=false'],check=True)
        sp.run(['xvfb-run','-a','-s','-screen 0 1024x768x24 -ac -nolisten tcp',sys.executable,
                '-B',str(HERE/'record.py'),'--private-display',str(out)],check=True)
        print(out)


if __name__ == '__main__':
    main()
