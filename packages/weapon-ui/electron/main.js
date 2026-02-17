const { app, BrowserWindow, Menu, dialog, ipcMain, nativeTheme, clipboard, nativeImage } = require("electron")
const { spawn, execSync } = require("child_process")
const { createServer } = require("net")
const path = require("path")
const fs = require("fs")
const http = require("http")

let server = null
let win = null
let serverUrl = ""

const SETTINGS_PATH = path.join(app.getPath("userData"), "settings.json")

function loadSettings() {
  try {
    return JSON.parse(fs.readFileSync(SETTINGS_PATH, "utf-8"))
  } catch {
    return {}
  }
}

function saveSettings(s) {
  fs.mkdirSync(path.dirname(SETTINGS_PATH), { recursive: true })
  fs.writeFileSync(SETTINGS_PATH, JSON.stringify(s, null, 2))
}

function findOpencode() {
  try {
    const cmd = process.platform === "win32" ? "where opencode" : "which opencode"
    return execSync(cmd, { encoding: "utf-8" }).trim().split("\n")[0]
  } catch {
    return null
  }
}

function getFreePort() {
  return new Promise((resolve, reject) => {
    const srv = createServer()
    srv.listen(0, () => {
      const port = srv.address().port
      srv.close(() => resolve(port))
    })
    srv.on("error", reject)
  })
}

function healthCheck(url, retries = 30, interval = 500) {
  return new Promise((resolve, reject) => {
    let attempts = 0
    const check = () => {
      http
        .get(`${url}/global/health`, (res) => {
          let body = ""
          res.on("data", (c) => (body += c))
          res.on("end", () => {
            try {
              const data = JSON.parse(body)
              if (data.healthy) return resolve(data)
            } catch {}
            retry()
          })
        })
        .on("error", retry)
    }
    const retry = () => {
      if (++attempts >= retries) return reject(new Error("Server health check timed out"))
      setTimeout(check, interval)
    }
    check()
  })
}

async function startHostMode() {
  const bin = findOpencode()
  if (!bin) return null

  const port = await getFreePort()
  const url = `http://localhost:${port}`

  server = spawn(bin, ["serve", "--port", String(port)], {
    stdio: "pipe",
    env: { ...process.env },
  })
  server.stdout.on("data", (d) => process.stdout.write(d))
  server.stderr.on("data", (d) => process.stderr.write(d))
  server.on("error", (err) => console.error("Server error:", err.message))
  server.on("exit", (code) => {
    console.log("Server exited:", code)
    server = null
  })

  try {
    await healthCheck(url)
    console.log(`Server healthy at ${url}`)
  } catch (err) {
    console.error("Server failed to start:", err.message)
    if (server) server.kill()
    server = null
    return null
  }

  return url
}

function createWindow() {
  nativeTheme.themeSource = "dark"

  Menu.setApplicationMenu(Menu.buildFromTemplate([
    { label: "Edit", submenu: [
      { label: "Undo", accelerator: "CmdOrCtrl+Z", role: "undo" },
      { label: "Redo", accelerator: "Shift+CmdOrCtrl+Z", role: "redo" },
      { type: "separator" },
      { label: "Cut", accelerator: "CmdOrCtrl+X", role: "cut" },
      { label: "Copy", accelerator: "CmdOrCtrl+C", role: "copy" },
      { label: "Paste", accelerator: "CmdOrCtrl+V", role: "paste" },
      { label: "Select All", accelerator: "CmdOrCtrl+A", role: "selectAll" },
    ]},
    { label: "View", submenu: [
      { label: "Reload", accelerator: "CmdOrCtrl+R", role: "reload" },
      { label: "Dev Tools", accelerator: "F12", role: "toggleDevTools" },
    ]},
  ]))

  const settings = loadSettings()
  const bounds = settings.windowBounds || { width: 1280, height: 860 }

  win = new BrowserWindow({
    width: bounds.width,
    height: bounds.height,
    x: bounds.x,
    y: bounds.y,
    minWidth: 800,
    minHeight: 500,
    backgroundColor: "#111111",
    frame: false,
    titleBarStyle: process.platform === "darwin" ? "hiddenInset" : "hidden",
    title: "OmegaCode",
    trafficLightPosition: { x: 12, y: 10 },
    webPreferences: {
      preload: path.join(__dirname, "preload.js"),
      contextIsolation: true,
      nodeIntegration: false,
    },
  })

  const saveBounds = () => {
    if (win && !win.isMinimized()) {
      const s = loadSettings()
      s.windowBounds = win.getBounds()
      saveSettings(s)
    }
  }
  win.on("resize", saveBounds)
  win.on("move", saveBounds)

  win.loadFile(path.join(__dirname, "..", "index.html"))

}

function registerIPC() {
  ipcMain.handle("dialog:openDirectory", async () => {
    // Detect WSL and open there if available, otherwise use home
    let defaultPath = app.getPath("home")
    if (process.platform === "win32") {
      const fs = require("fs")
      // Check common WSL distros
      const distros = ["Ubuntu", "Debian", "kali-linux", "openSUSE-Leap"]
      for (const d of distros) {
        const wslHome = `\\\\wsl.localhost\\${d}\\home`
        try {
          if (fs.existsSync(wslHome)) {
            // Try to find the user's home inside WSL
            const users = fs.readdirSync(wslHome).filter((f) => !f.startsWith("."))
            if (users.length === 1) {
              defaultPath = `\\\\wsl.localhost\\${d}\\home\\${users[0]}`
            } else {
              defaultPath = wslHome
            }
            break
          }
        } catch {}
      }
    }
    const result = await dialog.showOpenDialog(win, {
      properties: ["openDirectory"],
      title: "Choose a project directory",
      defaultPath,
    })
    if (result.canceled) return null
    let selected = result.filePaths[0]
    // If path is a WSL UNC path, convert to Linux-style for the server
    // \\wsl.localhost\Distro\home\user -> /home/user
    // \\wsl$\Distro\home\user -> /home/user
    const wslMatch = selected.match(/^\\\\wsl(?:\.localhost|\$)\\[^\\]+\\?(.*)$/i)
    if (wslMatch) {
      selected = "/" + wslMatch[1].replace(/\\/g, "/")
    }
    return selected
  })

  ipcMain.handle("app:getServerUrl", () => serverUrl)
  ipcMain.handle("app:getPlatform", () => process.platform)
  ipcMain.handle("app:getPath", (_, name) => app.getPath(name))

  ipcMain.handle("clipboard:readImage", () => {
    console.log("[Main] clipboard:readImage called")
    const image = clipboard.readImage()
    console.log("[Main] Image empty:", image.isEmpty())
    if (image.isEmpty()) return null
    const result = {
      dataUrl: image.toDataURL(),
      width: image.getSize().width,
      height: image.getSize().height,
    }
    console.log("[Main] Returning image, size:", result.width, "x", result.height)
    return result
  })

  ipcMain.handle("clipboard:hasImage", () => {
    return clipboard.hasImage() && !clipboard.readImage().isEmpty()
  })

  ipcMain.on("window:minimize", () => win && win.minimize())
  ipcMain.on("window:maximize", () => {
    if (!win) return
    win.isMaximized() ? win.unmaximize() : win.maximize()
  })
  ipcMain.on("window:close", () => win && win.close())
}

async function launch() {
  const settings = loadSettings()

  registerIPC()

  // Client mode: user has a saved remote URL
  if (settings.mode === "client" && settings.serverUrl) {
    serverUrl = settings.serverUrl
    try {
      await healthCheck(serverUrl, 3, 1000)
      console.log(`Client mode: connected to ${serverUrl}`)
      createWindow()
      return
    } catch {
      console.log("Saved server unreachable, trying host mode")
    }
  }

  // Host mode: find and spawn opencode
  const url = await startHostMode()
  if (url) {
    serverUrl = url
    saveSettings({ mode: "host", serverUrl: url })
    createWindow()
    return
  }

  // No opencode found, no saved server — prompt for URL
  serverUrl = "http://localhost:4096"
  saveSettings({ mode: "client", serverUrl })
  console.log("opencode not found on PATH. Defaulting to localhost:4096")
  console.log("Start opencode manually: opencode serve --port 4096")
  createWindow()
}

app.whenReady().then(launch)

app.on("activate", () => {
  if (BrowserWindow.getAllWindows().length === 0) createWindow()
})

app.on("window-all-closed", () => {
  if (server) {
    server.kill()
    server = null
  }
  if (process.platform !== "darwin") app.quit()
})

app.on("before-quit", () => {
  if (server) {
    server.kill()
    server = null
  }
})
