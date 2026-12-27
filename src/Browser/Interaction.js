// Wait for fonts so the first measurement uses the final label sizes
export function observeLayoutImpl(canvas, measure) {
  const mobile = matchMedia('(width <= 820px)')
  const reduced = matchMedia('(prefers-reduced-motion: reduce)')
  const update = () => measure({ mobile: mobile.matches, reduced: reduced.matches })
  document.fonts.ready.then(() => {
    const observer = new ResizeObserver(update)
    observer.observe(canvas)
    observer.observe(document.body)
    reduced.addEventListener('change', update)
  })
}

// WebKit can send mouse events after scrolling on a touch-only screen
export const supportsHoverImpl = () => matchMedia('(any-hover: hover)').matches

// web-pointerevents has no Eq instance for PointerId
export const samePointerImpl = (a, b) => a === b

// Keep keyboard activation available when suppressing a click after a drag
export const isPointerClickImpl = event => event.isTrusted && Boolean(event.pointerType ?? event.detail)

// Touch events keep the finger identities even when the browser cancels a pointer
export function observeSwipeImpl(canvas, swipe) {
  let pair
  const clear = () => { pair = undefined }
  const zoomed = () => (window.visualViewport?.scale ?? 1) > 1
  const passive = { passive: true }
  // A third finger can land outside the graph
  window.addEventListener('touchstart', ({ touches }) => {
    clear()
    if (touches.length !== 2 || zoomed()) return
    const fingers = Array.from(touches)
    if (fingers.every(t => canvas.contains(t.target))) pair = fingers
  }, passive)
  canvas.addEventListener('touchend', ({ touches, changedTouches }) => {
    if (!pair || zoomed()) return clear()
    const ends = Array.from(touches).concat(Array.from(changedTouches))
    const moves = pair.map(start => {
      const end = ends.find(t => t.identifier === start.identifier)
      return end && { x: end.clientX - start.clientX, y: end.clientY - start.clientY }
    })
    clear()
    if (moves.every(Boolean)) swipe(...moves)
  }, passive)
  canvas.addEventListener('touchcancel', clear, passive)
  window.addEventListener('blur', clear)
  window.addEventListener('resize', clear)
  window.visualViewport?.addEventListener('resize', clear)
}
