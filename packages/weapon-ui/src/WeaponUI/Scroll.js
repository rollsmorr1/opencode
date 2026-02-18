var _pinned = true
var _cleanup = null
var BOTTOM_THRESHOLD = 80

export const init = function () {
  if (_cleanup) _cleanup()
  _pinned = true

  var container = null
  var disposed = false
  var resizeObs = null
  var mutationObs = null
  var mutationDebounce = null

  function isNearBottom() {
    if (!container) return true
    return (
      container.scrollHeight - container.scrollTop - container.clientHeight <
      BOTTOM_THRESHOLD
    )
  }

  function pin() {
    if (_pinned && container && !disposed) {
      container.scrollTop = container.scrollHeight
    }
  }

  function onScroll() {
    _pinned = isNearBottom()
  }

  function onContentChanged() {
    requestAnimationFrame(pin)
  }

  function attach(el) {
    if (container === el) return
    detach()
    container = el
    _pinned = true

    el.addEventListener("scroll", onScroll, { passive: true })

    resizeObs = new ResizeObserver(function () {
      requestAnimationFrame(pin)
    })
    resizeObs.observe(el)

    mutationObs = new MutationObserver(function (mutations) {
      var dominated = mutations.every(function (m) {
        return (
          m.type === "characterData" ||
          (m.type === "childList" &&
            m.target.hasAttribute &&
            m.target.hasAttribute("data-stream-id"))
        )
      })
      if (dominated) {
        if (mutationDebounce) return
        mutationDebounce = setTimeout(function () {
          mutationDebounce = null
          onContentChanged()
        }, 100)
      } else {
        if (mutationDebounce) {
          clearTimeout(mutationDebounce)
          mutationDebounce = null
        }
        onContentChanged()
      }
    })
    mutationObs.observe(el, {
      childList: true,
      subtree: true,
      characterData: true,
    })
  }

  function detach() {
    if (container) container.removeEventListener("scroll", onScroll)
    if (resizeObs) resizeObs.disconnect()
    if (mutationObs) mutationObs.disconnect()
    if (mutationDebounce) clearTimeout(mutationDebounce)
    mutationDebounce = null
    container = null
  }

  var watcher = new MutationObserver(function () {
    var el = document.querySelector(".messages")
    if (el && el !== container) attach(el)
    else if (!el && container) detach()
  })
  var root = document.getElementById("app") || document.body
  watcher.observe(root, { childList: true, subtree: true })

  var el = document.querySelector(".messages")
  if (el) attach(el)

  _cleanup = function () {
    disposed = true
    detach()
    watcher.disconnect()
    _cleanup = null
  }
}

export const scrollToBottom = function () {
  var el = document.querySelector(".messages")
  if (el) {
    _pinned = true
    el.scrollTop = el.scrollHeight
  }
}
