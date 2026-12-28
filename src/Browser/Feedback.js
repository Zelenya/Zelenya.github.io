// web-html 4.1.1 reads readyState instead of visibilityState
export const isHiddenImpl = () => document.hidden
