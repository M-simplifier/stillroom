"""Render the wind and waves from Aya Field. Add two soft rail contacts."""
import array, io, math, random, subprocess, sys, wave
from pathlib import Path

def master():
    with wave.open('coast.wav') as w:
        assert (w.getsampwidth(),w.getframerate(),w.getnchannels())==(3,48000,2)
        # Keep the high 16 bits of the Aya master. Box-filter pairs to 24 kHz.
        raw=w.readframes(w.getnframes())
    n=24*24000
    pcm=array.array('i',[0])*(n*2)
    for i,(a,b) in enumerate(zip(raw[2::3],raw[1::3])):
        j=(i//4*2+i%2)%(2*n)
        pcm[j]+=((a if a<128 else a-256)*256+b)
    # Match the wrap with a small pre-roll and then add two soft bogie contacts.
    for i in range(1440):
        q=i/1440
        for c in [0,1]:
            j=i*2+c
            pcm[j]=int((1-q)*pcm[-2880+j]+q*pcm[j])
    rnd=random.Random(72)
    for beat in range(16):
        for offset,amp in [(0,1),(.208,.67)]:
            start=int((.2+beat*1.5+offset)*24000)
            for k in range(6100):
                t=k/24000
                noise=rnd.uniform(-1,1)
                body=math.sin(math.tau*(92*t+0.23*(1-math.exp(-60*t))))+0.28*math.sin(1450*t)
                value=int(amp*8500*min(1,850*t)*(body*math.exp(-24*t)+.52*noise*math.exp(-96*t)))
                pcm[2*(k+start)]+=value
                pcm[2*(k+start)+1]+=round(value*.9)
    for i in range(160):
        for j in (2*i,2*i+1,-2*i-1,-2*i-2):pcm[j]=round(pcm[j]*(i/160)**.5)
    rms=math.sqrt(sum(v*v for v in pcm)/len(pcm))
    factor=min(32767*.029/rms,20700/max(map(abs,pcm)))
    out=array.array('h',(round(v*factor) for v in pcm))
    print('shore.wav','rms dB',round(20*math.log10(rms*factor/32767),1),'peak',round(max(map(abs,out))/32768,3),'seam',max(abs(out[0]-out[-2]),abs(out[1]-out[-1])))
    buf=io.BytesIO()
    with wave.open(buf,'wb') as w:
        w.setparams((2,2,24000,n,"NONE",""));w.writeframes(out)
    Path('shore.wav').write_bytes(buf.getvalue())

if __name__ == '__main__':
    if len(sys.argv) != 2 or Path.cwd() in (Path(__file__).resolve().parent, Path(__file__).resolve().parents[1]/"music"):
        raise SystemExit("In a new working folder run Shore.py PATH_TO_AYA_SCORE_EXE")
    subprocess.run([sys.argv[1],"field","render",Path(__file__).with_name("coast.json"),"coast.wav"],check=True)
    master()
