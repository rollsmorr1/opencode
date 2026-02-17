// Stream interceptor: opens its own SSE connection and updates
// text elements directly in the DOM at 60fps.
// Completely independent of PureScript/Halogen.

import { marked } from "marked"

marked.setOptions({ gfm: true, breaks: true })

const buf = {}

// RAF loop: flush dirty buffers to DOM
;(function flush() {
  for (const id in buf) {
    if (!buf[id].dirty) continue
    const el = document.querySelector(`[data-stream-id="${id}"]`)
    if (el) {
      el.innerHTML = buf[id].html
      buf[id].dirty = false
    }
  }
  requestAnimationFrame(flush)
})()

// Determine server URL and open SSE
async function start() {
  let url = "http://localhost:4096"
  if (window.electronAPI) {
    try {
      url = await window.electronAPI.getServerUrl()
    } catch (e) {}
  }

  // Wait for Halogen to connect and find the directory from the URL it uses
  // by observing the DOM for the footer showing "connected"
  let dir = ""
  const match = document.cookie.match(/directory=([^;]+)/)
  if (match) dir = match[1]

  // Try to get directory from the page - check if there's a known path
  // We'll just try connecting without directory first, then with it
  function connect(directory) {
    const eventUrl = url + "/event" + (directory ? "?directory=" + encodeURIComponent(directory) : "")
    console.log("[stream] connecting to", eventUrl)
    const es = new EventSource(eventUrl)

    es.onmessage = (event) => {
      try {
        const data = JSON.parse(event.data)
        if (data.type === "message.part.updated" && data.properties) {
          const part = data.properties.part
          const partId = part?.id || data.properties.partId
          if (part && part.type === "text" && typeof part.text === "string" && partId) {
            console.log("[stream] text update:", partId, "len:", part.text.length)
            buf[partId] = { html: marked.parse(part.text), dirty: true }
          }
        }
      } catch (e) {}
    }

    es.onerror = () => {
      console.log("[stream] connection error, retrying in 3s")
      es.close()
      setTimeout(() => connect(directory), 3000)
    }
  }

  // Wait a moment for the app to initialize and determine the directory
  setTimeout(() => {
    // Find the directory from the existing SSE connection URL
    // The app logs "Connecting to event stream: <url>" — we can't easily intercept that
    // Instead, just connect without a directory filter (we'll get all events)
    connect("")
  }, 2000)
}

start()
