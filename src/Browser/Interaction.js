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
export const isPointerClickImpl = event => event.isTrusted && Boolean(event.detail || event.pointerType)
