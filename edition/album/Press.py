"""Engrave the Haskell takes with Aya 0.4, then press the 24 kHz edition.

Run in a working directory. Files here can be replaced. The published WAVs
are not changed by this program. Standard library only, Windows x64.
"""
from pathlib import Path
from array import array
import argparse
import json
import math
import subprocess
import sys
import wave

HERE = Path(__file__).resolve().parent
TITLES = {"01":"水のひかり", "02":"橋の下で", "03":"白いシャツの午後",
          "04":"夜の渡し", "05":"海の見える席"}

def timbre(instrument, name, gain, pan, send, attack, release, cutoff, tone, delay=0.015):
    patch = dict(attack=attack, release=release, cutoff=cutoff, resonance=.04, tone=tone,
                 delaySend=delay, delayBeats=.75, delayFeedback=.16)
    return dict(instrument=instrument, name=name, gain=gain, pan=pan, patch=patch), send

# On the electric keys the struck tine and the damped body share one touch.
# The little high partial speaks before the large hammer begins to sing.
def palette():
    return {
        "Keys": [timbre("piano","ピアノ",1.52,-.06,.34,.001,1.85,10500,.41)],
        "Felt": [timbre("piano","フェルト",1.47,-.14,.36,.002,1.69,6100,.28)],
        "Tines":[timbre("bell","電気ピアノ・金属棒",.83,.21,.43,.004,1.05,4650,.031,.046),
                 timbre("piano","電気ピアノ・胴",.74,.075,.28,.009,1.2,2600,.18)],
        "Palm": [timbre("pluck","指先",1.05,-.32,.2,.005,.34,1460,.15)],
        "Bow":  [timbre("bowed","弓",.58,.12,.55,.52,.98,2900,.19)],
        "Air":  [timbre("snare","ブラシ",.32,.22,.33,.029,.25,5400,.22)],
        "Drop": [timbre("bell","水滴",.65,.29,.64,.012,1.4,4200,.055,.095)]
    }

def score(number):
    if number == "01":
        return HERE/"01.score.json"
    header, *parts = Path(number+".take").read_text(encoding="utf8").splitlines()
    tempo, meter, bars = json.loads(header)
    beats = bars*meter
    tracks, clips, patterns, sends = [], [], [], []
    for part in parts:
        voice, raw = part.split(" ", 1)
        notes = [[round(t,6),round(d,6),int(k),round(v,6)] for t,d,k,v in json.loads(raw)]
        patterns.append(dict(id=voice, length=beats, notes=notes))
        for layer, (track,send) in enumerate(palette()[voice]):
            ident = voice.lower()+str(layer)
            if track["instrument"] == "piano":
                points = [[round(beats*i/8,4),level] for i,level in enumerate(
                    [.29,.37,.21,.32,.28,.40,.31,.36,.26])]
                track.update(automation=[dict(parameter="pedal",points=points)])
            tracks.append(dict(id=ident, **track))
            clips.append(dict(track=ident, pattern=voice, at=0))
            sends.append(dict(id=ident,sends=[dict(to="room", gain=send)]))
    room = dict(id="room",inserts=[dict(type="reverb",mix=1,decay=3.4 if number=="04" else 2.8,
                                       preDelayMs=21),dict(type="highpass",hz=135)])
    mixer = dict(tracks=sends,buses=[room],master=[dict(type="limiter",ceilingDb=-1.8)])
    song = dict(version=1,id="seat"+number,title=TITLES[number],tempo=tempo,bars=bars,
                beatsPerBar=meter,masterGain=.88,tracks=tracks,patterns=patterns,clips=clips,mixer=mixer)
    target = Path(number+".score.json")
    target.write_text(json.dumps(song,ensure_ascii=False,indent=2),encoding="utf8")
    return target

def press(number, rawfile):
    with wave.open(str(rawfile)) as w:
        if (w.getsampwidth(),w.getframerate(),w.getnchannels(),sys.byteorder)!=(3,48000,2,"little"):
            raise ValueError("Expected a 48 kHz stereo 24-bit Aya master on little-endian hardware")
        raw = w.readframes(w.getnframes())
    # The first piece is the director's original loop, including the tail
    # folded into its first bar. Subsequent pieces keep the last chord intact.
    stereo = array("i", [0])*(48*48000 if number=="01" else len(raw)//12*2)
    size = len(stereo)
    high = array("h", bytearray(len(raw)//3*2))
    view = memoryview(high).cast("B")
    view[0::2] = raw[1::3]
    view[1::2] = raw[2::3]
    for i in range(0,len(high)-3,4):
        j = (i//2)%size
        stereo[j] += high[i]+high[i+2]
        stereo[j+1] += high[i+1]+high[i+3]
    if number!="01":
        threshold = max(abs(min(stereo)),max(stereo))*.00075
        last = next((i for i in range(size-1,-1,-1) if abs(stereo[i])>threshold),0)
        length = min(size,(last//2+6900)*2)
        del stereo[length:]
        for i in range(4800):
            for c in (1,2):
                stereo[-i*2-c] = round(stereo[-i*2-c]*i/4800)
    rms = math.sqrt(sum(v*v for v in stereo)/len(stereo))
    scale = min(32767*.057/rms,20700/max(-min(stereo),max(stereo)))
    out = array("h",(round(v*scale) for v in stereo))
    print(number, "%.3fs, %.2f dBFS rms, %.2f dBFS peak" %
          (len(out)/48000,20*math.log10(rms*scale/32768),
           20*math.log10(max(max(out),-min(out))/32768)))
    with wave.open(number+".wav","wb") as w:
        w.setparams((2,2,24000,len(out)//2,"NONE",""))
        w.writeframes(out.tobytes())

def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("aya", type=Path, help="Aya 0.4 source tree with dist/Aya/aya-score.exe")
    parser.add_argument("tracks", nargs="*", help="Track numbers, e.g. 02 05 (all by default)")
    args = parser.parse_args()
    if Path.cwd() in (HERE, HERE.parent/"music"):
        parser.error("Run from a separate working directory to keep the album intact")
    directory = args.aya.resolve()
    aya = directory/"dist/Aya/aya-score.exe"
    if subprocess.check_output([aya, "--version"], text=True).strip() != "0.4.0":
        raise ValueError("This score uses Aya 0.4.0")
    subprocess.run(["runghc", "-Wall", "-i"+str(HERE), "-i"+str(directory/"src"),
                    HERE/"Album.hs"],check=True)
    for n in args.tracks or TITLES:
        if n not in TITLES:
            raise ValueError(n)
        project = n+".aya"
        subprocess.run([aya,"build",score(n),project],check=True)
        subprocess.run([aya,"render",project,n+".master.wav"],check=True)
        press(n, n+".master.wav")

if __name__ == "__main__":
    main()
