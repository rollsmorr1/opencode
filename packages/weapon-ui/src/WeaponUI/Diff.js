// Myers O(ND) diff on arrays of strings, returns array of {tag, text}
export const diffArrays = (oldArr) => (newArr) => {
  const N = oldArr.length
  const M = newArr.length
  if (N === 0 && M === 0) return []
  if (N === 0) return newArr.map(t => ({ tag: "added", text: t }))
  if (M === 0) return oldArr.map(t => ({ tag: "removed", text: t }))

  const max = N + M
  const vSize = 2 * max + 1
  const v = new Int32Array(vSize)
  v.fill(-1)
  const offset = max
  const trace = []

  outer:
  for (let d = 0; d <= max; d++) {
    const snap = new Int32Array(v)
    trace.push(snap)
    for (let k = -d; k <= d; k += 2) {
      let x
      if (k === -d || (k !== d && v[offset + k - 1] < v[offset + k + 1])) {
        x = v[offset + k + 1]
      } else {
        x = v[offset + k - 1] + 1
      }
      let y = x - k
      while (x < N && y < M && oldArr[x] === newArr[y]) { x++; y++ }
      v[offset + k] = x
      if (x >= N && y >= M) break outer
    }
  }

  const edits = []
  let x = N, y = M
  for (let d = trace.length - 1; d > 0; d--) {
    const prev = trace[d - 1]
    const k = x - y
    let prevK
    if (k === -d || (k !== d && prev[offset + k - 1] < prev[offset + k + 1])) {
      prevK = k + 1
    } else {
      prevK = k - 1
    }
    const prevX = prev[offset + prevK]
    const prevY = prevX - prevK
    while (x > prevX && y > prevY) { x--; y--; edits.push({ tag: "context", text: oldArr[x] }) }
    if (d > 0) {
      if (x === prevX) { y--; edits.push({ tag: "added", text: newArr[y] }) }
      else { x--; edits.push({ tag: "removed", text: oldArr[x] }) }
    }
  }
  while (x > 0 && y > 0) { x--; y--; edits.push({ tag: "context", text: oldArr[x] }) }
  while (x > 0) { x--; edits.push({ tag: "removed", text: oldArr[x] }) }
  while (y > 0) { y--; edits.push({ tag: "added", text: newArr[y] }) }

  edits.reverse()
  return edits
}
