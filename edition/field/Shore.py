"""Score and master the view through Stillroom's open window with Aya Field."""

import argparse
import json
import math
import subprocess
import sys
import tempfile
import wave
from array import array
from pathlib import Path


RATE = 24_000
AYA_RATE = 2 * RATE
SECONDS = 24
FRAMES = RATE * SECONDS
OVERLAP = 3


def water():
    """Wind in the window frame, a second current further out, and five swells."""
    yield dict(id="sill", source="wind", seconds=SECONDS + OVERLAP,
               distance=2.3, width=.71, brightness=.33,
               pan=[[0, -.08], [6, -.22], [12, .14], [21, -.17], [27, -.11]],
               gain=[[0, .52], [3, .45], [8, .56], [12, .39], [15, .54],
                     [19, .40], [23, .46], [27, .51]])
    yield dict(id="offshore", source="wind", seconds=SECONDS + OVERLAP,
               distance=5.1, width=.96, brightness=.48, pan=.12,
               gain=[[0, .31], [3, .28], [6, .41], [11, .36], [14, .26],
                     [18, .44], [23, .36], [27, .30]])

    # The last wave breaks before the wrap. Its foam drifts into the opening.
    for i, (at, length, strength, side, light) in enumerate([
        (1.44, 6.8, .54, -.26, .36),
        (5.81, 7.4, .62,  .23, .29),
        (11.4, 6.2, .48, .08, .42),
        (15.3, 7.7, .60, -.29, .34),
        (20.1, 6.9, .51,  .19, .31),
    ]):
        yield dict(id=f"wave-{i}", source="breaker", at=at, seconds=length,
                   width=.96, brightness=light, gain=strength,
                   activity=[[0, .74], [.32*length, .83], [length, .49]],
                   pan=[[0, side], [.46*length, side*.58], [length, -side*.68]],
                   distance=[[0, 9], [.42*length, 3.4], [length, 9]])


def wheels():
    """Two axles crossing each joint. The other bogie answers through the floor."""
    strength = [.89, .73, .84, 1, .94, .77, .42, .88,
                .86, .95, .79, .59, .83, .99, .88, .73]
    for j, level in enumerate(strength):
        phase = math.tau * j / len(strength)
        # The train coasts a little between joints. Both clocks meet on the wrap.
        joint = .81 + 1.5*j + .077*math.sin(phase) - .029*math.sin(2*phase)
        spacing = .172 + .005*math.cos(phase)
        yield dict(id=f"approach-{j}", source="shingle", at=joint-.28, seconds=.77,
                   pan=-.12, width=.64, brightness=.07, activity=.39,
                   distance=4.8, gain=.61*level)
        for axle, load in enumerate((.80 + .14*math.cos(2.1*j), 1)):
            at = joint + axle*spacing
            amount = load*level
            pan = -.19 + .22*axle
            key = f"joint-{j}-{axle}"
            # Short scrape against steel, then the lower sound of the carriage.
            yield dict(id=key+"-lip", source="shingle", seconds=.115, at=at,
                       pan=pan, width=.50, brightness=.19, distance=3.1,
                       activity=.73, gain=[[0, 3.02*amount], [.017, 2.30*amount],
                                            [.043, .74*amount], [.107, 0]])
            for name, delay, pitch, gain, length in [
                ("web", .001, 987 - 91*axle, .105, .092),
                ("rim", .006, 343 - 37*axle, .208, .105),
                ("floor", .009, 97 - 21*axle, .74, .228),
                ("frame", .021, 64 + 5*axle, .47, .253),
            ]:
                pitch *= 1 + .04*math.sin(j*2.5)
                yield dict(id=key+"-"+name, source="resonance", seconds=length,
                           at=at+delay, brightness=.23, pan=pan, distance=1.9,
                           activity=1.91,
                           hz=[[0, pitch*1.18], [length*.16, pitch], [length, pitch*.91]],
                           gain=[[0, gain*amount], [.11*length, .90*gain*amount],
                                 [.35*length, .29*gain*amount], [.88*length, 0]])
            # The last pair on the far bogie belongs in the opening second.
            far = (at + 4.8*spacing) % SECONDS
            yield dict(id=key+"-far", source="shingle", seconds=.154,
                       at=far, pan=.19, width=.47, brightness=.08,
                       distance=6.9, activity=.69, gain=1.12*amount)
            yield dict(id=key+"-suspension", source="resonance", seconds=.184,
                       at=far+.012, pan=.12, brightness=.14, activity=1.84,
                       distance=6.1, hz=[[0, 182], [.035, 137-11*axle], [.17, 119]],
                       gain=[[0, .47*amount], [.049, .22*amount], [.16, 0]])


def render(aya, folder, name, seconds, gestures):
    scene = folder / (name + ".json")
    recording = folder / (name + ".wav")
    score = dict(seconds=seconds, seed=725823, gain=.75,
                 gestures=[dict(g, group=name) for g in gestures])
    scene.write_text(json.dumps(score, indent=2), encoding="utf-8")
    subprocess.run([aya, "field", "render", scene, recording], check=True)
    with wave.open(str(recording)) as stream:
        if stream.getparams()[:4] != (2, 3, AYA_RATE, seconds * AYA_RATE):
            raise ValueError("Expected 48 kHz stereo PCM24 from Aya Field")
        raw = stream.readframes(stream.getnframes())
    # Left-align each PCM24 sample in a signed word. Mastering sets the scale.
    packed = bytearray(len(raw)//3*4)
    packed[1::4], packed[2::4], packed[3::4] = raw[0::3], raw[1::3], raw[2::3]
    samples = array("i")
    samples.frombytes(packed)
    if sys.byteorder != "little":
        samples.byteswap()
    return samples


def loop_sea(samples):
    # Head and tail are different noise. Keep their summed power constant.
    length = AYA_RATE * OVERLAP
    tail_start = 2 * AYA_RATE * SECONDS
    for i in range(length):
        u = i/(length-1)
        angle = .5 * math.pi * u*u*(3-2*u)
        head, tail = math.sin(angle), math.cos(angle)
        for k in (2*i, 2*i+1):
            samples[k] = round(head*samples[k] + tail*samples[tail_start+k])
    del samples[tail_start:]
    return samples


def rms(samples):
    return math.sqrt(sum(v*v for v in samples) / len(samples))


def downsample(samples):
    # Circular 31-tap half-band FIR with a Blackman window, before 2:1 decimation.
    def tap(k):
        p = math.pi*k/15
        w = .42 + .50*math.cos(p) + .08*math.cos(2*p)
        return math.sin(math.pi*k/2)*w/(math.pi*k)

    taps = [(2*k, tap(k)) for k in range(1, 15, 2)]
    norm = .5 + 2*sum(w for _, w in taps)
    padded = samples[-30:] + samples + samples[:30]
    for i in range(30, len(samples)+30, 4):
        for j in (i, i+1):
            value = .5*padded[j]
            for offset, w in taps:
                value += w*(padded[j-offset]+padded[j+offset])
            yield value / norm


def master(sea, rail):
    # Match the previous master at 0.029 RMS and leave headroom for the piano.
    sea_gain, rail_gain = .0255/rms(sea), .013/rms(rail)
    mixed = array("d", (s*sea_gain + r*rail_gain for s, r in zip(sea, rail, strict=True)))
    pcm = array("d", downsample(mixed))
    gain = .029*32768 / rms(pcm)
    result = array("h", (round(v*gain) for v in pcm))
    print(f"{len(result)//2} frames, RMS {20*math.log10(rms(result)/32768):.2f} dBFS, "
          f"peak {max(map(abs, result))/32768:.3f}")
    if sys.byteorder != "little":
        result.byteswap()
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("aya", help="Path to aya-score 0.5.0")
    parser.add_argument("output", type=Path, help="New WAV file to create")
    args = parser.parse_args()
    if args.output.suffix.lower() != ".wav":
        parser.error("The output filename must end in .wav.")
    if args.output.exists():
        parser.error("Please choose a new output path.")
    with tempfile.TemporaryDirectory(dir=args.output.parent) as tmp:
        folder = Path(tmp)
        sea = loop_sea(render(args.aya, folder, "water", SECONDS+OVERLAP, water()))
        rail = render(args.aya, folder, "wheels", SECONDS, wheels())
        pcm = master(sea, rail)
    with args.output.open("xb") as output, wave.open(output, "wb") as stream:
        stream.setparams((2, 2, RATE, FRAMES, "NONE", ""))
        stream.writeframes(pcm)


if __name__ == "__main__":
    main()
