export function policyRate(bp: number) {
  return (bp / 100).toFixed(2) + '%'
}

export function rateChange(bp: number) {
  return bp === 0 ? 'Hold' : (bp > 0 ? '+' : '−') + String(Math.abs(bp)) + ' bp'
}

export function forecastRate(tenths: number) {
  return (tenths / 10).toFixed(1).replace('-', '−') + '%'
}

export function forecastChange(a: number, b: number) {
  const delta = b - a
  return (delta > 0 ? '+' : '') + (delta / 10).toFixed(1).replace('-', '−') + ' pp'
}
