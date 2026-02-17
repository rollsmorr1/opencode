export const isElectron = typeof window !== "undefined" && typeof window.electronAPI !== "undefined"

export const _openDirectory = () => (window.electronAPI ? window.electronAPI.openDirectory() : Promise.resolve(null))

export const _getServerUrl = () =>
  window.electronAPI ? window.electronAPI.getServerUrl() : Promise.resolve("http://localhost:4096")

export const _clipboardReadImage = () =>
  window.electronAPI ? window.electronAPI.clipboardReadImage() : Promise.resolve(null)

export const _clipboardHasImage = () =>
  window.electronAPI ? window.electronAPI.clipboardHasImage() : Promise.resolve(false)
