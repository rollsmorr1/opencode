var _heights = {}
var _cleanup = null
var _pinned = true
var _container = null
var BOTTOM_THRESHOLD = 80

export const initVirtualScroll = function (onScroll) {
  return function () {
    if (_cleanup) _cleanup()
    _heights = {}
    _pinned = true

    var container = null
    var raf = null
    var resizeObs = null
    var mutationObs = null
    var itemResizeObs = null
    var mutationDebounce = null
    var disposed = false

    function isNearBottom() {
      if (!container) return true
      return container.scrollHeight - container.scrollTop - container.clientHeight < BOTTOM_THRESHOLD
    }

    function measureAll() {
      if (!container || disposed) return
      container.querySelectorAll("[data-virt-idx]").forEach(function (el) {
        var idx = el.getAttribute("data-virt-idx")
        if (idx != null) {
          _heights[idx] = el.getBoundingClientRect().height
        }
      })
    }

    function notify() {
      if (!container || disposed) return
      if (raf) return
      raf = requestAnimationFrame(function () {
        raf = null
        if (disposed) return
        measureAll()
        onScroll(container.scrollTop)(container.clientHeight)()
      })
    }

    function observeItems() {
      if (!container || !itemResizeObs) return
      container.querySelectorAll("[data-virt-idx]").forEach(function (el) {
        if (!el._virtObs) {
          el._virtObs = true
          itemResizeObs.observe(el)
        }
      })
    }

    function onUserScroll() {
      _pinned = isNearBottom()
      notify()
    }

    function onContentChanged() {
      observeItems()
      notify()
      if (_pinned && container) {
        requestAnimationFrame(function () {
          if (container && !disposed) {
            container.scrollTop = container.scrollHeight
          }
        })
      }
    }

    function attach(el) {
      if (container === el) return
      detach()
      container = el
      _container = el
      _pinned = true

      el.addEventListener("scroll", onUserScroll, { passive: true })

      resizeObs = new ResizeObserver(function () {
        notify()
        if (_pinned && container) {
          container.scrollTop = container.scrollHeight
        }
      })
      resizeObs.observe(el)

      itemResizeObs = new ResizeObserver(function () {
        notify()
        if (_pinned && container) {
          container.scrollTop = container.scrollHeight
        }
      })

      mutationObs = new MutationObserver(function (mutations) {
        var dominated = mutations.every(function (m) {
          return m.type === "characterData" ||
            (m.type === "childList" && m.target.hasAttribute && m.target.hasAttribute("data-stream-id"))
        })
        if (dominated) {
          if (mutationDebounce) return
          mutationDebounce = setTimeout(function () {
            mutationDebounce = null
            onContentChanged()
          }, 100)
        } else {
          if (mutationDebounce) { clearTimeout(mutationDebounce); mutationDebounce = null }
          onContentChanged()
        }
      })
      mutationObs.observe(el, { childList: true, subtree: true, characterData: true })

      observeItems()
      notify()
    }

    function detach() {
      if (container) {
        container.removeEventListener("scroll", onUserScroll)
      }
      if (resizeObs) resizeObs.disconnect()
      if (itemResizeObs) itemResizeObs.disconnect()
      if (mutationObs) mutationObs.disconnect()
      if (raf) cancelAnimationFrame(raf)
      if (mutationDebounce) clearTimeout(mutationDebounce)
      raf = null
      mutationDebounce = null
      container = null
      _container = null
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

    return _cleanup
  }
}

export const getHeights = function () {
  var result = []
  for (var k in _heights) {
    result.push({ idx: parseInt(k, 10), height: _heights[k] })
  }
  return result
}

export const clearHeights = function () {
  _heights = {}
}

export const scrollToBottom = function () {
  if (_container) {
    _pinned = true
    _container.scrollTop = _container.scrollHeight
  }
}
