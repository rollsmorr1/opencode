import { marked } from "marked"

marked.setOptions({
  gfm: true,
  breaks: true,
})

function renderMentionTags(html) {
  const parts = html.split(
    /(<code[^>]*>[\s\S]*?<\/code>|<pre[^>]*>[\s\S]*?<\/pre>)/gi
  )
  return parts
    .map((part, i) => {
      if (i % 2 === 1) return part
      return part.replace(
        /@([\w.\/_-]+\.[\w]+)/g,
        '<span class="mention-tag"><span class="mention-at">@</span>$1</span>'
      )
    })
    .join("")
}

export const parseMarkdown = (text) => renderMentionTags(marked.parse(text))

const streamBuffer = {}
const pendingIds = new Set()
let rafId = null

function writePending() {
  for (const id of pendingIds) {
    const el = document.querySelector(`[data-stream-id="${id}"]`)
    if (el) {
      const raw = streamBuffer[id]
      if (el._lastLen !== raw.length) {
        el.innerHTML = renderMentionTags(marked.parse(raw))
        el._lastLen = raw.length
      }
    }
  }
  pendingIds.clear()
}

function flushStream() {
  rafId = null
  writePending()
}

function scheduleFlush() {
  if (rafId === null) {
    rafId = requestAnimationFrame(flushStream)
  }
}

export const updateStreamElement = (id) => (text) => () => {
  streamBuffer[id] = text
  pendingIds.add(id)
  scheduleFlush()
}

export const getStreamCache = (id) => () => {
  return streamBuffer[id] || ""
}

export const clearStreamBuffer = () => {
  for (const id in streamBuffer) delete streamBuffer[id]
  pendingIds.clear()
  if (rafId !== null) {
    cancelAnimationFrame(rafId)
    rafId = null
  }
}

export const flushStreamSync = () => {
  if (rafId !== null) {
    cancelAnimationFrame(rafId)
    rafId = null
  }
  writePending()
}
