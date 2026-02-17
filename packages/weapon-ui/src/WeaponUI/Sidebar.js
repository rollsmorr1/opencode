export const now = () => Date.now()
export const confirm_ = (msg) => () => window.confirm(msg)
export const prompt_ = (msg) => (defaultVal) => () => window.prompt(msg, defaultVal)
