import assert from 'node:assert/strict'

// Inspect actual visible SVG labels, not just the accessible description.
// The image, caption and post must all describe the same frozen observation.
export async function checkShareCard(dialog, locale, expected) {
  const img = dialog.locator('img').first()
  assert.equal(await img.getAttribute('lang'), locale)
  const { labels, title } = await img.evaluate(async image => {
    await image.decode()
    const svg = decodeURIComponent(image.src.slice(image.src.indexOf(',') + 1))
    const doc = new DOMParser().parseFromString(svg, 'image/svg+xml')
    return {
      labels: Array.from(doc.querySelectorAll('text'), el => el.textContent),
      title: doc.querySelector('title')?.textContent,
    }
  })
  for (const label of expected) assert.ok(labels.includes(label), locale + ' card missing ' + label)
  const caption = await dialog.locator('p[lang]').textContent()
  const post = new URL(await dialog.locator('a[href*="intent"]').getAttribute('href'))
  assert.ok(caption && post.searchParams.get('url'))
  assert.equal(await img.getAttribute('alt'), caption)
  assert.equal(title, caption)
  assert.equal(post.searchParams.get('text'), caption)
  return { caption, labels, url: post.searchParams.get('url') }
}
