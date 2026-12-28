// Run before the app bundle and first paint. Keep the same key and tab
// precedence as readTheme() for returning visitors and quota-limited tabs.
;(() => {
  for (const key of ['plether.insights.theme.v1', 'plether.insights.hedge.theme.v1']) {
    for (const store of ['sessionStorage', 'localStorage']) {
      try {
        const saved = window[store].getItem(key)
        const theme = saved === 'white' ? 'ivory' : saved
        if (theme !== 'plum' && theme !== 'ivory') continue
        document.documentElement.dataset.insightsTheme = theme
        if (theme === 'ivory') document.querySelector('meta[name="theme-color"]').content = '#efeee6'
        return
      } catch { /* Storage may be disabled. The stylesheet defaults to Plum. */ }
    }
  }
})()
