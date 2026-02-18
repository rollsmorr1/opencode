export const dismiss_ = () => {
  if (typeof window.__dismissSplash === "function") {
    window.__dismissSplash()
  }
}
