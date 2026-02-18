var _heights = {}
var _cleanup = null

export const initVirtualScroll = function (onScroll) {
  return function () {
    if (_cleanup) _cleanup()
    _heights = {}

    var container = null
    var raf = null
    var resizeObs = null
    var mutationObs = null
    var itemResizeObs = null
    var disposed = false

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

    function attach(el) {
      if (container === el) return
      detach()
      container = el

      el.addEventListener("scroll", notify, { passive: true })

      resizeObs = new ResizeObserver(notify)
      resizeObs.observe(el)

      itemResizeObs = new ResizeObserver(notify)

      mutationObs = new MutationObserver(function () {
        observeItems()
        notify()
      })
      mutationObs.observe(el, { childList: true, subtree: true, characterData: true })

      observeItems()
      notify()
    }

    function detach() {
      if (container) {
        container.removeEventListener("scroll", notify)
      }
      if (resizeObs) resizeObs.disconnect()
      if (itemResizeObs) itemResizeObs.disconnect()
      if (mutationObs) mutationObs.disconnect()
      if (raf) cancelAnimationFrame(raf)
      raf = null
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
