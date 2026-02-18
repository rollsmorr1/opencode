export const getItem = (key) => () => {
  const value = localStorage.getItem(key)
  console.log("[Storage] get", key, "=", value)
  return value
}

export const setItem = (key) => (value) => () => {
  console.log("[Storage] set", key, "=", value)
  localStorage.setItem(key, value)
}
