import { marked } from "marked"

marked.setOptions({
  gfm: true,
  breaks: true,
})

export const parseMarkdown = (text) => marked.parse(text)

// Streaming buffer: stores latest HTML per part ID
// A RAF loop continuously flushes buffered updates to the DOM
const streamBuffer = {}
let rafRunning = false

function flushStream() {
  for (const id in streamBuffer) {
    const el = document.querySelector(`[data-stream-id="${id}"]`)
    if (el) {
      if (el._lastLen !== streamBuffer[id].length) {
        el.innerHTML = streamBuffer[id]
        el._lastLen = streamBuffer[id].length
      }
    }
  }
  rafRunning = true
  requestAnimationFrame(flushStream)
}

// Start the flush loop once
requestAnimationFrame(flushStream)

export const updateStreamElement = (id) => (html) => () => {
  streamBuffer[id] = html
}

export const getStreamCache = (id) => () => {
  return streamBuffer[id] || ""
}
