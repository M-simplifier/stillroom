# The open window

Wind moves across the window while five waves break along the shore. Listen for
two axles crossing a rail joint, then a quieter pair under the far end of the car.
The last wave washes into the first three seconds of the 24-second loop.

Run this from `edition` with Python 3.10 or later and Aya 0.5.0. Set `$aya` to
the path of your copy of `aya-score.exe`. Choose a new filename for the preview.

```powershell
python .\field\Shore.py $aya .\preview.wav
(Get-FileHash .\preview.wav).Hash -eq (Get-FileHash .\music\shore.wav).Hash
```

Edit `water()` for the wind and surf or `wheels()` for timing and resonance.
Aya Field synthesizes both scores from seed 725823. Python's standard library
handles the overlap, mix and conversion to stereo 24 kHz, 16-bit PCM. The
comparison returned `True` on Windows with Python 3.14.2 and Aya 0.5.0.
