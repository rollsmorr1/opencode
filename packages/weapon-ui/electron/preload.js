const { contextBridge, ipcRenderer } = require("electron")

contextBridge.exposeInMainWorld("electronAPI", {
  openDirectory: () => ipcRenderer.invoke("dialog:openDirectory"),
  getServerUrl: () => ipcRenderer.invoke("app:getServerUrl"),
  getPlatform: () => ipcRenderer.invoke("app:getPlatform"),
  getPath: (name) => ipcRenderer.invoke("app:getPath", name),
  minimize: () => ipcRenderer.send("window:minimize"),
  maximize: () => ipcRenderer.send("window:maximize"),
  close: () => ipcRenderer.send("window:close"),
  clipboardReadImage: () => ipcRenderer.invoke("clipboard:readImage"),
  clipboardHasImage: () => ipcRenderer.invoke("clipboard:hasImage"),
})
