export const getMentionContext = () => {
  const el = document.querySelector(".prompt-input")
  if (!el) return { active: false, query: "", start: 0 }
  const pos = el.selectionStart
  const text = el.value.substring(0, pos)
  const atIdx = text.lastIndexOf("@")
  if (atIdx < 0) return { active: false, query: "", start: 0 }
  if (atIdx > 0 && !/\s/.test(text.charAt(atIdx - 1)))
    return { active: false, query: "", start: 0 }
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
