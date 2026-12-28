import { cpSync, mkdirSync, readdirSync, readFileSync, rmSync, writeFileSync } from 'node:fs'
import { build } from 'esbuild'
import { parseHTML } from 'linkedom'
import { main } from './output/Main/index.js'

const title = 'Jay · Projects, interests, and skills'
const description = 'Explore Jay’s projects in functional programming, design, drawing, and gardening: from Impure Pics and the FP ABC Book to Stilt House and Job Hunt Simulator.'
const home = 'https://zelenya.com/'

const minify = !process.argv.includes('--dev')
// Inline the Care font so its first paint uses the final glyphs
const styles = await build({
  entryPoints: ['css/graph.css'],
  bundle: true,
  write: false,
  supported: { nesting: false },
  loader: { '.woff2': 'dataurl' },
  external: ['fonts/outfit.woff2', 'img/pics/back.webp'],
  minify
})

const { window } = parseHTML(`<!doctype html>
<!-- Edit src/ and build.mjs, then run npm run build -->
<html lang="en">
<head>
  <meta charset="utf-8">
  <meta name="viewport" content="width=device-width, initial-scale=1">
  <title>${title}</title>
  <meta name="description" content="${description}">
  <link rel="canonical" href="${home}">
  <meta property="og:type" content="website">
  <meta property="og:url" content="${home}">
  <meta property="og:title" content="${title}">
  <meta property="og:description" content="${description}">
  <meta name="twitter:card" content="summary">
  <meta name="twitter:title" content="${title}">
  <meta name="twitter:description" content="${description}">
  <link rel="icon" href="img/refresh.png">
  <link rel="preload" as="image" href="img/pics/care.webp" fetchpriority="high" media="(scripting: enabled)">
  <link rel="preload" as="image" href="img/pics/back.webp" fetchpriority="low">
  <script>
    const root = document.documentElement.classList
    root.add('starting', 'introducing')
    // WebKit can freeze the fade while the main font loads
    setTimeout(() => root.remove('introducing'), 120)
    function showLinks() {
      if (!root.contains('starting')) return
      root.remove('starting')
      if ([...document.fonts].some(font => font.status !== 'loaded')) root.add('system-font')
    }
    function awaitGraph() {
      if (document.hidden) document.addEventListener('visibilitychange', awaitGraph, { once: true })
      else setTimeout(showLinks, 2000)
    }
    awaitGraph()
  </script>
  <script defer src="graph.js" onerror="showLinks()"></script>
  <style>${styles.outputFiles[0].text}</style>
</head>
<body>
  <main aria-labelledby="title">
    <h1 id="title" class="visually-hidden">${title}</h1>
    <div id="graph"></div>
  </main>
</body>
</html>`)
globalThis.window = window
main()

// Embed the original masks, including their attribution, with the links
for (const link of window.document.querySelectorAll('li.link')) {
  const svg = readFileSync(`img/icons/${link.id}.svg`, 'base64')
  link.querySelector('.icon').style.maskImage = `url(data:image/svg+xml;base64,${svg})`
}

rmSync('dist', { recursive: true, force: true })
mkdirSync('dist')
for (const entry of ['CNAME', 'favicon.ico', 'css', 'img', 'fonts']) {
  cpSync(entry, `dist/${entry}`, { recursive: true })
}
await build({
  stdin: { contents: "import { start } from './output/Browser.Interaction/index.js'; start()", resolveDir: process.cwd() },
  bundle: true,
  minify,
  outfile: 'dist/graph.js'
})
const { packages } = JSON.parse(readFileSync('spago.lock', 'utf8'))
const notices = Object.entries(packages).flatMap(([name, { version }]) => {
  const pkg = name + '-' + version
  const dir = '.spago/p/' + pkg
  if (name === 'hylograph-forces') {
    cpSync(dir + '/LICENSE', 'dist/hylograph-forces-LICENSE.txt')
    return []
  }
  return readdirSync(dir).filter(file => file.startsWith('LICENSE')).sort().map(file =>
    pkg + '/' + file + '\n' + readFileSync(dir + '/' + file, 'utf8'))
})
writeFileSync('dist/licenses.txt', notices.join('\n\n'))
writeFileSync('dist/index.html', window.document.toString() + '\n')
