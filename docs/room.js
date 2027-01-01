(() => {
  'use strict'
  const get = id => document.getElementById(id)
  const jp = document.documentElement.lang === 'ja'
  const region = get('window'), view = get('picture')
  const film = view.querySelector('video'), shore = get('shore'), music = get('piano')
  const buttons = document.querySelectorAll('[data-music]')
  const text = (a,b) => jp ? a : b
  let travelling = false, listening = false, timer, fade
  function wake() {
    clearTimeout(timer)
    region.classList.remove('idle')
    if (travelling) timer = setTimeout(() => region.classList.add('idle'), 2500)
  }

  // The recording is finite. Holding a frame still never rewinds the music.
  function wheels() {
    cancelAnimationFrame(fade)
    const start = performance.now(), initial = shore.volume
    const target = travelling && listening ? 0.64 : 0
    if (target) shore.play().catch(() => {})
    function ramp(now) {
      const x = Math.min(1,Math.max(0,(now-start)/(target ? 840 : 420)))
      shore.volume = initial + (target-initial)*x*x*(3-2*x)
      if (x<1) fade = requestAnimationFrame(ramp)
      else if (!target) shore.pause()
    }
    fade = requestAnimationFrame(ramp)
  }
  shore.volume = 0
  music.volume = 0.75
  function setMusic(on) {
    listening = on
    get('notice').textContent = ''
    for (const button of buttons) {
      button.setAttribute('aria-pressed',String(on))
      button.querySelector('span').textContent = on ? text('音を止める','Pause music') : text('音を聴く','Play music')
    }
    if (on) music.play().catch(error => {
      if (error.name==='AbortError' || !listening) return
      setMusic(false)
      get('notice').textContent = text('音源を開けませんでした','Could not play the audio.')
    })
    else music.pause()
    wheels()
    wake()
  }
  function travel(on) {
    travelling = on
    film.muted = true
    get('notice').textContent = ''
    region.classList.toggle('riding',on)
    view.setAttribute('aria-pressed',String(on))
    view.setAttribute('aria-label',on ? text('ここで止める','Stop here') : text('車窓の映像を再生','Play the train ride'))
    if (on) {
      if (film.ended) film.currentTime = 0
      film.play().catch(error => {
        if (error.name==='AbortError' || !travelling) return
        travel(false)
        get('notice').textContent = text('映像を開けませんでした','Could not play the preview.')
      })
    } else film.pause()
    wheels()
    wake()
  }
  view.addEventListener('click',() => travel(!travelling))
  for (const b of buttons) b.addEventListener('click',() => setMusic(!listening))
  region.addEventListener('pointermove',event => {
    if (!travelling || event.pointerType === 'touch') return
    const rect = region.getBoundingClientRect()
    if (rect.bottom - event.clientY < Math.max(72, rect.height * 0.16)) wake()
  })
  region.addEventListener('focusin',wake)
  film.addEventListener('ended',() => travel(false))
  music.addEventListener('ended',() => setMusic(false))
  music.addEventListener('timeupdate', () => {
    const s = Math.floor(music.currentTime)
    get('track').querySelector('time').textContent = Math.floor(s/60)+':'+String(s%60).padStart(2,'0')
    get('track').style.setProperty('--progress',(100*music.currentTime/(music.duration||64))+'%')
  })
  document.addEventListener('keydown',e => { if (e.key==='Escape' && travelling) travel(false) })
  document.addEventListener('visibilitychange',() => {
    if (document.hidden && travelling) {
      travel(false)
      cancelAnimationFrame(fade)
      shore.pause()
      shore.volume = 0
    }
  })
})()
