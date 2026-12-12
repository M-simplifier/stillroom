// A small browser arrangement of the opening four plates.
// The desktop version plays lossless masters and computes its own light on the GPU.
'use strict';
const $ = selector => document.querySelector(selector);
const ja = document.documentElement.lang === 'ja';
const say = (a,b) => ja ? a : b;
const body = document.body, canvas = $('canvas'), ctx = canvas.getContext('2d');
const view = $('#view'), sound = $('#sound'), buttons = [...document.querySelectorAll('li button')];
const coast = $('.coast');
let ready = false, open = false, seconds = 0, last = 0, exposure = 0, pending = 0, hint;
let chosen = 0, playing = false, interacted = false, fade = 0, serial = 0;
const tracks = buttons.map((_,i) => clip('0'+(i+1)));
const wind = clip('shore');
wind.loop = true;
wind.volume = 0;
function clip(name){
  const song = new Audio();
  song.preload = 'none';
  song.src = 'media/'+name+'.mp3';
  return song;
}
const art = ['sky','cape','village','reeds'].map(name=>{
  const img=new Image();
  img.src='media/'+name+'.webp';
  return img;
});
const wrap=(x,p)=>((x%p)+p)%p;
const {sin,cos}=Math;
const noise=n=>wrap(sin(n*127.1)*37657,1);
const strokes=Array.from({length:940},(_,n)=>{
  const y=noise(n+102)**2;
  return [1087+(noise(n+694)*2-1)*(45+y*174),500+y*347,
    (0.43+y)*noise(n+50)*27,0.5+y*1.5,noise(n+99)*5];
});
function paint(t,k){
  if(!ready)return;
  const w=canvas.width,h=canvas.height;
  const zoom = Math.min(Math.max(w/1600,h/900),w/1080);
  const delta = h/zoom-900, top=delta*.46, sill=delta*.54;
  const [sky,cape,village,grass]=art;
  const c=ctx;
  c.setTransform(zoom,0,0,zoom,(w-1600*zoom)/2,top*zoom);
  if(delta>0){
    c.drawImage(sky,0,0,2400,120,0,-top,1600,81+top);
    c.drawImage(sky,0,120,2400,855,0,80,1600,571);
    c.drawImage(sky,0,975,2400,375,0,650,1600,251+sill);
  }else c.drawImage(sky,0,0,1600,900);
  if(k>0){
    c.fillStyle='#fffacd';
    for(const [x,y,r,s,n] of strokes){
      const a=.5+.48*sin(n*13+t*(n*.4+1));
      c.globalAlpha=k*a*.68;
      c.fillRect(x+4*cos(t+n),y,r*a,s);
    }
    c.globalAlpha=1;
  }
  const boat=wrap(1007+2.48*t,2050)-180;
  c.drawImage(village,0,620,360,100,boat-129.6,493.4,259.2,72);
  const x=wrap(2172-t*4.4,2470)-732;
  c.drawImage(village,0,0,1220,620,x,214,732,361);
  c.drawImage(cape,wrap(810-7.3*t,3060)-1300,0,1300,720);
  if(k>0){
    c.globalAlpha=k;c.save();c.translate(0,sill);
    c.fillStyle='#18363c';c.fillRect(0,747,1600,3);c.fillRect(0,773,1600,2);
    for(let a=wrap(682-t*176,1500)-1500;a<1600;a+=1500)c.fillRect(a,690,16,220);
    for(let a=wrap(-t*213,1660)-1660;a<1600;a+=1660)c.drawImage(grass,a,600,1700,320);
    c.fillStyle='#172f36';c.fillRect(0,878,1600,25);c.restore();
  }
  c.globalAlpha=(1-k)*.13;c.fillStyle='#e9e1ca';c.fillRect(0,-top,1600,900+delta);c.globalAlpha=1;
}
function size(){
  const d=Math.min(devicePixelRatio||1,2,2230/coast.offsetWidth);
  canvas.width=Math.round(coast.offsetWidth*d);
  canvas.height=Math.round(coast.offsetHeight*d);
  paint(seconds,exposure);
}
function frame(ms){
  pending=0;
  const dt=Math.max(0,(ms-last)/1000);
  last=ms;
  if(open)seconds+=dt;
  exposure=Math.max(0,Math.min(1,exposure+dt*(open?1/.84:-1/.42)));
  const y=exposure*exposure*(3-2*exposure);
  paint(seconds,y);
  if(open||exposure>0)pending=requestAnimationFrame(frame);
}
new ResizeObserver(size).observe(coast);
Promise.all(art.map(x=>x.decode())).then(()=>{ready=true;size()}).catch(()=>{$('#status').textContent=say('車窓の読み込みに失敗しました。','Could not load the view.')});
function labels(){
  sound.setAttribute('aria-pressed',playing);
  $('#sound span').textContent=playing?say('音を消す','Mute'):say('音を聴く','Play music');
  buttons.forEach((b,i)=>b.setAttribute('aria-pressed',playing&&chosen===i));
}
function ambience(){
  clearInterval(fade);
  const target=open&&playing?.76:0;
  const initial=wind.volume;
  if(target>0)wind.play().catch(()=>{});
  const start=performance.now();
  fade=setInterval(()=>{
    const part=Math.min(1,(performance.now()-start)/(target?760:320));
    wind.volume=initial+(target-initial)*part;
    if(part===1){clearInterval(fade);if(target===0)wind.pause()}
  },32)
}
function listen(i,on){
  const token=++serial;
  interacted=true;
  if(i!==chosen){tracks[chosen].pause();tracks[chosen].currentTime=0;chosen=i}
  playing=on;
  $('#status').textContent='';
  if(playing){
    tracks[i].play().catch(()=>{
      if(token!==serial)return;
      playing=false;labels();ambience();
      $('#status').textContent=say('もう一度、曲名を押してください。','Press the title again to play.');
    });
  }else tracks[i].pause();
  labels();ambience();
}
buttons.forEach((b,i)=>{
  b.onclick=()=>listen(i,i!==chosen||!playing);
  tracks[i].onended=()=>{if(playing&&i===chosen)listen((i+1)%tracks.length,true)}
});
sound.onclick=()=>listen(chosen,!playing);
function toggle(){
  if(open)seconds+=Math.max(0,(performance.now()-last)/1000);
  open=!open;
  body.classList.toggle('riding',open);
  view.setAttribute('aria-pressed',open);
  view.setAttribute('aria-label',open?say('作業に戻る','Back to work'):say('窓をひらく','Open the window'));
  $('.try').inert=open;
  $('header').inert=open;
  if(open){view.focus({preventScroll:true});body.classList.add('hint')}
  clearTimeout(hint);hint=setTimeout(()=>body.classList.remove('hint'),2800);
  if(open&&!interacted)listen(chosen,true);else ambience();
  last=performance.now();
  if(!pending)pending=requestAnimationFrame(frame);
}
view.onclick=toggle;$('#ride').onclick=toggle;
document.addEventListener('keydown',e=>{if(open&&e.key==='Escape')toggle()});
document.addEventListener('visibilitychange',()=>{if(open&&document.hidden)toggle()});
new IntersectionObserver(([entry])=>{if(open&&entry.intersectionRatio<.4)toggle()},{threshold:[.4]}).observe(coast);
