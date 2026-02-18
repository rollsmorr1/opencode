export const getMentionContext = () => {
  const el = document.querySelector(".prompt-input")
  if (!el) return { active: false, query: "", start: 0 }
  const pos = el.selectionStart
  const text = el.value.substring(0, pos)
  const atIdx = text.lastIndexOf("@")
  if (atIdx < 0) return { active: false, query: "", start: 0 }
  if (atIdx > 0 && !/\s/.test(text.charAt(atIdx - 1))) return { active: false, query: "", start: 0 }
  const after = text.substring(atIdx + 1)
  if (/\s/.test(after)) return { active: false, query: "", start: 0 }
  return { active: true, query: after, start: atIdx }
}

export const setCaretPosition = (pos) => () => {
  const el = document.querySelector(".prompt-input")
  if (el) {
    el.setSelectionRange(pos, pos)
    el.focus()
  }
}

export const isUrl = (text) => {
  try {
    const url = new URL(text.trim())
    return url.protocol === "http:" || url.protocol === "https:"
  } catch {
    return false
  }
}

export const getUrlDisplay = (urlStr) => {
  try {
    const url = new URL(urlStr.trim())
    // Return hostname + pathname, truncated if too long
    let display = url.hostname + url.pathname
    if (display.length > 40) {
      display = display.substring(0, 37) + "..."
    }
    return display
  } catch {
    return urlStr.substring(0, 40)
  }
}

export const getClipboardTextImpl = (event) => () => {
  if (!event || !event.clipboardData) return null
  return event.clipboardData.getData("text/plain") || null
}

// Track modifier keys globally since ClipboardEvent doesn't have them
let _shiftKeyHeld = false

if (typeof document !== "undefined") {
  document.addEventListener("keydown", (e) => {
    if (e.key === "Shift") _shiftKeyHeld = true
  })
  document.addEventListener("keyup", (e) => {
    if (e.key === "Shift") _shiftKeyHeld = false
  })
  // Reset on blur to avoid stuck state
  window.addEventListener("blur", () => {
    _shiftKeyHeld = false
  })
}

export const isShiftKey = (_event) => {
  return _shiftKeyHeld
}
