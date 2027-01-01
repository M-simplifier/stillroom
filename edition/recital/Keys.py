"""Make the Stillroom keyboard from Aya 0.5.0. Python 3, standard library."""

import argparse
import json
import math
import subprocess
import sys
import tempfile
import wave
from array import array
from pathlib import Path


# Seven seconds between strikes. Pack the first six, fading the last half
# second of the room. The seventh second lets Aya settle before the next key.
RATE = 24000
PITCHES = {
    "linen": range(34, 83, 3),
    "sun": range(34, 83, 3),
    "sail": range(43, 72, 4),
    "bead": range(62, 87, 3),
}


def timbre(voice, gain, pan, attack, release, cutoff, tone, send, pedal=None):
    patch = dict(attack=attack, release=release, cutoff=cutoff, resonance=.06,
                 tone=tone, delaySend=0, delayFeedback=0)
    track = dict(name=voice, instrument=voice, gain=gain, pan=pan, patch=patch)
    if pedal is not None:
        track["automation"] = [dict(parameter="pedal", points=[[0, pedal]])]
    return track, send


def score(name):
    # velocity, gate, decay and the layers that share each touch
    velocity, gate, decay, layers = {
        "linen": (.34, 2.80, 3.25, [
            timbre("piano", 1.58, -.02, .0032, 1.8, 4700, .21, .42, .58)]),
        "sun": (.62, 2.48, 3.0, [
            timbre("piano", 1.49, .02, .0016, 1.9, 8500, .42, .36, .50)]),
        "sail": (.38, 2.88, 3.9, [
            timbre("bowed", .67, -.21, .89, 1.47, 2100, .12, .64),
            timbre("glass", .19, .27, 1.20, 1.7, 1640, .09, .58)]),
        "bead": (.38, .47, 3.8, [
            timbre("bell", .69, .27, .012, 1.63, 3550, .045, .73),
            timbre("piano", .71, .11, .007, 1.20, 2700, .16, .58, .43)]),
    }[name]
    notes = [[7*i, gate, k, velocity] for i, k in enumerate(PITCHES[name])]
    length = 7*len(notes)
    tracks, clips, sends = [], [], []
    for i, (layer, send) in enumerate(layers):
        ident = "hand" + str(i)
        tracks.append(dict(id=ident, **layer))
        clips.append(dict(track=ident, pattern="keys", at=0))
        sends.append(dict(id=ident, sends=[dict(to="room", gain=send)]))
    room = dict(id="room", inserts=[
        dict(type="reverb", mix=1, decay=decay, preDelayMs=27),
        dict(type="highpass", hz=145),
    ])
    return dict(version=1, title="Stillroom / " + name, id=name, tempo=60,
                bars=len(notes), beatsPerBar=7, masterGain=.84,
                tracks=tracks, patterns=[dict(id="keys", length=length, notes=notes)],
                clips=clips, mixer=dict(tracks=sends, buses=[room]))


def downsample(data):
    # PCM24, stereo, 48 kHz. Half-band FIR [-1,0,9,16,9,0,-1] / 32.
    # Read the upper 16 bits, then normalize in floating point.
    src = array("h", [0]) * (len(data)//3 + 16)
    view = memoryview(src).cast("B")[16:-16]
    view[::2] = data[1::3]
    view[1::2] = data[2::3]
    return array("f", ((16*src[j] + 9*(src[j-2]+src[j+2])
                        - src[j-6] - src[j+6])/32
                       for i in range(8, len(src)-8, 4) for j in (i, i+1)))


def pack(name, source, target):
    with wave.open(str(source), "rb") as raw, wave.open(str(target), "wb") as out:
        if (raw.getsampwidth(), raw.getframerate(), raw.getnchannels()) != (3, 48000, 2):
            raise ValueError("Expected 48 kHz PCM24 stereo from Aya")
        out.setparams((2, 2, RATE, 0, "NONE", ""))
        for i, key in enumerate(PITCHES[name]):
            raw.setpos(i*7*48000)
            samples = downsample(raw.readframes(6*48000))
            if len(samples) != 12*RATE:
                raise ValueError("Truncated Aya render")
            # Preserve the register-dependent decay. Balance the early energy
            # only, except on the slow swell of the bowed strings.
            region = samples[2*RATE:4*RATE] if name == "sail" else samples[:RATE]
            rms = math.sqrt(sum(x*x for x in region)/len(region))
            peak = max(-min(samples), max(samples))
            if rms < 2 or peak > 32600:
                raise ValueError(f"Check the level at {name} {key}: {rms=} {peak=}")
            gain = min(5200/rms, 28500/peak)
            for j in range(RATE):
                samples[-j-1] *= (j//2)/(RATE//2)
            for j in range(32):
                samples[j] *= (j//2)/16
            out.writeframes(array("h", (round(x*gain) for x in samples)))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("aya_score", type=Path)
    parser.add_argument("directory", type=Path, help="An empty working directory")
    parser.add_argument("names", nargs="*", help="Optional subset of linen sun sail bead")
    args = parser.parse_args()
    if sys.byteorder != "little":
        parser.error("Use a little-endian machine")
    aya = args.aya_score.resolve()
    version = subprocess.check_output([aya, "--version"], text=True).strip()
    if version != "0.5.0":
        parser.error(f"Expected Aya 0.5.0, got {version}")
    args.directory.mkdir(exist_ok=True, parents=True)
    for name in args.names or PITCHES:
        if name not in PITCHES:
            parser.error("Unknown voice " + name)
        project = args.directory / (name + ".aya")
        manuscript = args.directory / (name + ".score.json")
        output = args.directory / (name + ".wav")
        if any(p.exists() for p in [project, manuscript, output]):
            parser.error(f"Output already exists for {name}")
        manuscript.write_text(json.dumps(score(name), indent=2) + "\n", encoding="utf8")
        subprocess.run([aya, "build", manuscript, project], check=True)
        subprocess.run([aya, "inspect", project], check=True)
        with tempfile.TemporaryDirectory(dir=args.directory) as work:
            recording = Path(work) / "take.wav"
            subprocess.run([aya, "render", project, recording], check=True)
            pack(name, recording, output)
        print(output, flush=True)


if __name__ == "__main__":
    main()
