export const initResize_ = (selector) => (cssVar) => (direction) => (min) => (max) => (onEnd) => () => {
  const layout = document.querySelector(".layout")
  if (!layout) return () => {}

  let startX = 0
  let startW = 0
  let dragging = false

  const onMouseMove = (e) => {
    if (!dragging) return
    const delta = e.clientX - startX
    const w = direction === "left"
      ? Math.min(max, Math.max(min, startW + delta))
      : Math.min(max, Math.max(min, startW - delta))
    layout.style.setProperty(cssVar, w + "px")
  }

  const onMouseUp = () => {
    if (!dragging) return
    dragging = false
    layout.classList.remove("resizing")
    document.removeEventListener("mousemove", onMouseMove)
    document.removeEventListener("mouseup", onMouseUp)
    const val = getComputedStyle(layout).getPropertyValue(cssVar).trim()
    onEnd(val)()
  }

  const onMouseDown = (e) => {
    if (!e.target.closest(selector)) return
    e.preventDefault()
    dragging = true
    startX = e.clientX
    startW = parseInt(getComputedStyle(layout).getPropertyValue(cssVar), 10) || 0
    layout.classList.add("resizing")
    document.addEventListener("mousemove", onMouseMove)
    document.addEventListener("mouseup", onMouseUp)
  }

  document.addEventListener("mousedown", onMouseDown)
  return () => {
    document.removeEventListener("mousedown", onMouseDown)
    document.removeEventListener("mousemove", onMouseMove)
    document.removeEventListener("mouseup", onMouseUp)
  }
}

export const setCssVar_ = (cssVar) => (value) => () => {
  const layout = document.querySelector(".layout")
  if (layout) layout.style.setProperty(cssVar, value)
}
