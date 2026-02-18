export const now_ = () => Date.now()
export const setInterval_ = (ms) => (cb) => () => setInterval(cb, ms)
export const clearInterval_ = (id) => () => clearInterval(id)
