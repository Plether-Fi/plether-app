// The chart font is monospaced for Latin text. Allow two columns for
// East Asian glyphs in the system fallback, including full-width punctuation.
export function chartTextColumns(label: string) {
  let columns = 0
  for (const char of label) {
    if (/[\p{Mark}\u2066-\u2069]/u.test(char)) continue
    columns += /[\p{Script=Han}\p{Script=Hangul}\u3000-\u30ff\uff01-\uff60]/u.test(char) ? 2 : 1
  }
  return columns
}
