export const rootClassesImpl = () => document.documentElement.classList

export function onInputImpl(canvas, interrupt) {
  canvas.addEventListener('pointerdown', interrupt, { once: true })
  canvas.addEventListener('focusin', interrupt, { once: true })
}

const finished = animations => Promise.allSettled(animations.map(a => a.finished))

export function awaitMeasurementsImpl(caption, timeout, ready) {
  let timer
  const expired = new Promise(resolve => { timer = setTimeout(resolve, timeout) })
  const introduced = finished(caption.getAnimations())
  const fonts = Promise.race([document.fonts.ready, expired])
  Promise.all([fonts, introduced]).then(() => {
    clearTimeout(timer)
    ready(document.fonts.status === 'loaded')
  })
}

export function afterAnimationsImpl(canvas, done) {
  finished(canvas.getAnimations({ subtree: true })).then(done)
}

export function observeLayoutImpl(canvas, measure) {
  // Once links are visible, only switch layouts at the reader's request
  const root = rootClassesImpl()
  if (!root.contains('starting')) {
    const care = canvas.querySelector('#care button')
    care.disabled = false
    care.addEventListener('click', () => {
      root.add('starting')
      observeLayoutImpl(canvas, measure)
    }, { once: true })
    return
  }
  const mobile = matchMedia('(width <= 820px)')
  const reduced = matchMedia('(prefers-reduced-motion: reduce)')
  const update = () => measure({ mobile: mobile.matches, reduced: reduced.matches })
  const observer = new ResizeObserver(update)
  observer.observe(canvas)
  observer.observe(document.body)
  reduced.addEventListener('change', update)
}
