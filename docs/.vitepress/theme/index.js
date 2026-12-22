// https://vitepress.dev/guide/custom-theme
//
// Keep VitePress navigation and local search. The audience switch lives
// outside the linked logo, in the first slot of the navigation content.
// Without its fonts: the theme's own fonts.css brings all fourteen Inter
// subsets; this site serves the two Latin subsets it needs from
// docs/public/fonts/ instead (style.css). Same typeface, fewer files.
import DefaultTheme from 'vitepress/theme-without-fonts'
import { h } from 'vue'
import AudienceSwitch from './AudienceSwitch.vue'
import './style.css'
import './family.css'
import './header.css'
import './home.css'
import { setUpPlayground } from './playground.js'

/** @type {import('vitepress').Theme} */
export default {
  extends: DefaultTheme,
  Layout: () => h(DefaultTheme.Layout, null, {
    'nav-bar-content-before': () => h(AudienceSwitch),
    'home-hero-actions-after': () => h('p', { class: 'playground-note' },
      'The playground runs in your browser. No SAP system needed.')
  }),

  enhanceApp({ router }) {
    if (import.meta.env.SSR) return
    // The Run button under a runnable ABAP example. One delegated listener for
    // the whole site — the browser half of docs/.vitepress/playground.mjs.
    // It answers with what arms the home page's self-starting example, which
    // a route change has to call again.
    const rearmPlayground = setUpPlayground()
    const onAfter = router.onAfterRouteChange
    router.onAfterRouteChange = (to) => {
      rearmPlayground?.()
      onAfter?.(to)
    }
  }
}
