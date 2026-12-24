// Run before the app bundle and first paint. Keep the same key and tab
// precedence as readTheme() for returning visitors and quota-limited tabs.
;(() => {
  for (const key of ['plether.insights.theme.v1', 'plether.insights.hedge.theme.v1']) {
    for (const store of ['sessionStorage', 'localStorage']) {
      try {
        const theme = window[store].getItem(key)
        if (theme !== 'plum' && theme !== 'white') continue
        document.documentElement.dataset.insightsTheme = theme
        if (theme === 'white') document.querySelector('meta[name="theme-color"]').content = '#f2f1e9'
        return
      } catch { /* Storage may be disabled. The stylesheet defaults to Plum. */ }
    }
  }
})()
