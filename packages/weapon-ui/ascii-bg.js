const CHARS = "ω∑∫π∞≈±∂√θλΔ∇εφ≠αβγδσμ".split("")
const CELL_SIZE = 36
const MOUSE_RADIUS = 140
const PHANTOM_RADIUS = 90
const FADE_LERP = 0.15
const BASE_FONT_SIZE = 14
const MAX_OPACITY = 0.15
const MARGIN = 0.05

const PHANTOMS = [
  { freqX: 0.0005, freqY: 0.00037, phaseX: 0, phaseY: Math.PI / 3 },
  { freqX: 0.00031, freqY: 0.00047, phaseX: Math.PI / 2, phaseY: 0 },
]

function gaussianFalloff(dist, radius) {
  return Math.exp(-(dist * dist) / (2 * radius * radius))
}

function initAsciiBackground() {
  const canvas = document.createElement("canvas")
  canvas.className = "ascii-background"
  canvas.setAttribute("aria-hidden", "true")
  document.body.appendChild(canvas)

  let cells = []
  const mouse = { x: -9999, y: -9999 }
  let startTime = performance.now()
  let raf = 0

  function buildGrid() {
    const w = window.innerWidth
    const h = window.innerHeight
    const cols = Math.ceil(w / CELL_SIZE)
    const rows = Math.ceil(h / CELL_SIZE)
    cells = []
    for (let row = 0; row < rows; row++) {
      for (let col = 0; col < cols; col++) {
        cells.push({
          char: CHARS[Math.floor(Math.random() * CHARS.length)],
          x: col * CELL_SIZE + CELL_SIZE / 2,
          y: row * CELL_SIZE + CELL_SIZE / 2,
          currentOpacity: 0,
          targetOpacity: 0,
        })
      }
    }
  }

  function resize() {
    const dpr = window.devicePixelRatio || 1
    const w = window.innerWidth
    const h = window.innerHeight
    canvas.width = w * dpr
    canvas.height = h * dpr
    canvas.style.width = w + "px"
    canvas.style.height = h + "px"
    const ctx = canvas.getContext("2d")
    if (ctx) ctx.scale(dpr, dpr)
    buildGrid()
  }

  function loop() {
    raf = requestAnimationFrame(loop)
    const ctx = canvas.getContext("2d")
    if (!ctx) return

    const w = window.innerWidth
    const h = window.innerHeight
    const t = performance.now() - startTime
    const cx = w * 0.5
    const cy = h * 0.5
    const ax = w * (0.5 - MARGIN)
    const ay = h * (0.5 - MARGIN)

    const phantomPositions = PHANTOMS.map((p) => ({
      x: cx + ax * Math.sin(p.freqX * t + p.phaseX),
      y: cy + ay * Math.sin(p.freqY * t + p.phaseY),
    }))

    for (let i = 0; i < cells.length; i++) {
      const cell = cells[i]
      const mdx = cell.x - mouse.x
      const mdy = cell.y - mouse.y
      let target = gaussianFalloff(Math.sqrt(mdx * mdx + mdy * mdy), MOUSE_RADIUS)

      for (let p = 0; p < phantomPositions.length; p++) {
        const ph = phantomPositions[p]
        const pdx = cell.x - ph.x
        const pdy = cell.y - ph.y
        const pVal = gaussianFalloff(Math.sqrt(pdx * pdx + pdy * pdy), PHANTOM_RADIUS)
        if (pVal > target) target = pVal
      }

      cell.targetOpacity = target
      const diff = cell.targetOpacity - cell.currentOpacity
      if (Math.abs(diff) > 0.001) {
        cell.currentOpacity += diff * FADE_LERP
      } else {
        cell.currentOpacity = cell.targetOpacity
      }
    }

    ctx.clearRect(0, 0, w, h)
    ctx.font = BASE_FONT_SIZE + 'px "JetBrains Mono", ui-monospace, monospace'
    ctx.textAlign = "center"
    ctx.textBaseline = "middle"
    ctx.fillStyle = "#484848"

    for (let i = 0; i < cells.length; i++) {
      const cell = cells[i]
      if (cell.currentOpacity < 0.005) continue
      ctx.globalAlpha = cell.currentOpacity * MAX_OPACITY
      ctx.fillText(cell.char, cell.x, cell.y)
    }

    ctx.globalAlpha = 1
  }

  window.addEventListener(
    "mousemove",
    (e) => {
      mouse.x = e.clientX
      mouse.y = e.clientY
    },
    { passive: true },
  )
  document.addEventListener("mouseleave", () => {
    mouse.x = -9999
    mouse.y = -9999
  })
  window.addEventListener("resize", resize)

  function checkVisibility() {
    const splash = document.getElementById("splash")
    const welcome = document.querySelector(".welcome")
    if (splash) {
      canvas.classList.add("visible")
      canvas.style.zIndex = "10000"
    } else if (welcome) {
      canvas.classList.add("visible")
      canvas.style.zIndex = "0"
    } else {
      canvas.classList.remove("visible")
      canvas.style.zIndex = "0"
    }
  }

  checkVisibility()
  const observer = new MutationObserver(checkVisibility)
  observer.observe(document.body, { childList: true, subtree: true })

  resize()
  raf = requestAnimationFrame(loop)
}

if (document.readyState === "loading") {
  document.addEventListener("DOMContentLoaded", initAsciiBackground)
} else {
  initAsciiBackground()
}
