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
