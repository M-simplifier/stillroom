"""An editable Aya performance of the opening, before the sampler."""
import argparse
import json
import subprocess
import sys
from pathlib import Path

sys.dont_write_bytecode = True
from Keys import score

HERE = Path(__file__).resolve().parent
# Relative dynamics in this independent, quieter room. The four patches
# are those used for the live keyboard. Keep each piano hand editable.
PARTS = {
    "Song":    ("sun",   "右手", .64),
    "Bass":    ("linen", "左手", .57),
    "Inside":  ("linen", "内声", .47),
    "Answer":  ("linen", "返事", .44),
    "Strings": ("sail",  "帆", .24),
    "Drops":   ("bead",  "窓", .12),
}


def manuscript():
    take = subprocess.check_output(
        ["runghc", "-XGHC2021", "-isrc", "recital/Opening.hs"], cwd=HERE.parent,
        text=True)
    by_hand = {hand: [] for hand in PARTS}
    for line in take.splitlines():
        hand, at, key, held, touch = line.split()
        by_hand[hand].append((int(at), int(key), int(held), float(touch)))
    tracks, patterns, clips, sends = [], [], [], []
    for hand, (voice, title, velocity) in PARTS.items():
        keys = score(voice)
        notes = [[f"{at}/48000", f"{gate}/48000", key, round(velocity*level, 6)]
                 for at, key, gate, level in sorted(by_hand[hand])]
        patterns.append(dict(id=hand, length=64, notes=notes))
        for i, layer in enumerate(keys["tracks"]):
            ident = hand.lower() + str(i)
            layer.update(id=ident, name=title + " / " + layer["instrument"])
            tracks.append(layer)
            sends.append(dict(id=ident, sends=[dict(to="room", gain=.4)]))
            clips.append(dict(track=ident, pattern=hand, at=0))
    room = score("linen")["mixer"]["buses"]
    return dict(version=1, title="灯りを返す / The Answering Window",
                id="answeringwindow", tempo=60, bars=16, beatsPerBar=4, masterGain=.70,
                tracks=tracks, patterns=patterns, clips=clips,
                mixer=dict(tracks=sends, buses=room))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("aya_score", type=Path)
    parser.add_argument("directory", type=Path)
    args = parser.parse_args()
    args.directory.mkdir(exist_ok=True, parents=True)
    aya = args.aya_score.resolve()
    if subprocess.check_output([aya, "--version"], text=True).strip() != "0.5.0":
        parser.error("Expected Aya 0.5.0")
    source = args.directory / "Opening.score.json"
    project = args.directory / "Opening.aya"
    if source.exists() or project.exists():
        parser.error("Choose a new output directory")
    source.write_text(json.dumps(manuscript(), indent=2, ensure_ascii=False) + "\n",
                      encoding="utf8")
    subprocess.run([aya, "build", source, project], check=True)
    subprocess.run([aya, "inspect", project], check=True)


if __name__ == "__main__":
    main()
