export const buildSegmentsImpl = (msgs) => (hasVisible) => (getRole) => (roleEq) => (mkMsg) => (mkActivity) => {
  const result = []
  var prevRole = null
  var i = 0
  while (i < msgs.length) {
    if (hasVisible(msgs[i])) {
      var role = getRole(msgs[i])
      var same = prevRole !== null && roleEq(prevRole)(role)
      result.push(mkMsg(same)(msgs[i]))
      prevRole = role
      i++
    } else {
      var span = []
      while (i < msgs.length && !hasVisible(msgs[i])) {
        span.push(msgs[i])
        i++
      }
      if (i >= msgs.length) {
        for (var j = 0; j < span.length; j++) result.push(mkMsg(false)(span[j]))
      } else {
        if (span.length > 0) prevRole = getRole(span[span.length - 1])
        result.push(mkActivity(span))
      }
    }
  }
  return result
}

export const computeVisible = (getH) => (total) => (scrollTop) => (viewportH) => (overscan) => {
  if (total === 0) return { start: 0, end: 0, topH: 0, bottomH: 0 }

  var sums = new Float64Array(total + 1)
  for (var i = 0; i < total; i++) sums[i + 1] = sums[i] + getH(i)

  var lo = 0, hi = total - 1
  while (lo < hi) {
    var mid = (lo + hi) >> 1
    if (sums[mid + 1] > scrollTop) hi = mid
    else lo = mid + 1
  }
  var rawStart = lo

  lo = rawStart
  hi = total - 1
  while (lo < hi) {
    var mid2 = (lo + hi + 1) >> 1
    if (sums[mid2] < scrollTop + viewportH) lo = mid2
    else hi = mid2 - 1
  }
  var rawEnd = lo

  var start = Math.max(0, rawStart - overscan)
  var end = Math.min(total - 1, Math.max(rawStart, rawEnd) + overscan)
  return {
    start: start,
    end: Math.max(start, end),
    topH: sums[start],
    bottomH: sums[total] - sums[Math.min(end + 1, total)]
  }
}
