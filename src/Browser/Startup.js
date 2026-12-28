const finished = element =>
  Promise.allSettled(element.getAnimations({ subtree: true }).map(a => a.finished))

// Leave time for layout before the two-second fallback in the page header.
async function ready(canvas) {
  let timer
  const timeout = new Promise(resolve => {
    timer = setTimeout(resolve, Math.max(0, 1500 - performance.now()))
  })
  await Promise.all([Promise.race([document.fonts.ready, timeout]), finished(canvas.querySelector('.care .label'))])
  clearTimeout(timer)
  if (document.fonts.status !== 'loaded') canvas.style.fontFamily = 'sans-serif'
  await new Promise(requestAnimationFrame)
}

export function observeImpl(canvas, measure) {
  const root = document.documentElement.classList
  const mobile = matchMedia('(width <= 820px)')
  const reduced = matchMedia('(prefers-reduced-motion: reduce)')
  let measured = false
  let interrupted = false

  function finish() {
    interrupted = true
    // Removing starting before the first measurement would flash the fallback list.
    if (measured) root.remove('starting', 'opening')
  }

  function update() {
    if (measured) finish()
    measure({ mobile: mobile.matches, reduced: reduced.matches })
    if (measured) return
    measured = true
    if (interrupted || reduced.matches) return finish()
    requestAnimationFrame(() => {
      if (root.replace('starting', 'opening')) finished(canvas).then(finish)
    })
  }

  function observe() {
    root.add('starting')
    const observer = new ResizeObserver(update)
    observer.observe(canvas)
    observer.observe(document.body)
    reduced.addEventListener('change', update)
  }

  canvas.addEventListener('pointerdown', finish, { once: true })
  canvas.addEventListener('focusin', finish, { once: true })
  ready(canvas).then(() => {
    if (root.contains('starting')) return observe()
    // Once the fallback links are visible, wait for the reader to request the graph.
    const care = canvas.querySelector('#care button')
    care.disabled = false
    care.addEventListener('click', observe, { once: true })
  })
}
