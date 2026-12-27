import { cpSync, mkdirSync, writeFileSync } from 'node:fs'
import { build } from 'esbuild'
import { parseHTML } from 'linkedom'
import { main } from './output/Main/index.js'

const minify = !process.argv.includes('--dev')
// Inline the Care font so its first paint uses the final glyphs
const styles = await build({
  entryPoints: ['css/graph.css'],
  bundle: true,
  write: false,
  loader: { '.woff2': 'dataurl' },
  external: ['fonts/outfit.woff2'],
  minify
})

const { window } = parseHTML(`<!doctype html>
<!-- Edit src/ and build.mjs, then run npm run build -->
<html lang="en">
<head>
  <meta charset="utf-8">
  <meta name="viewport" content="width=device-width, initial-scale=1">
  <title>Jay · Projects and interests</title>
  <link rel="icon" href="img/refresh.png">
  <script>
    const root = document.documentElement.classList
    root.add('starting', 'introducing')
    // WebKit can freeze the fade while the main font loads
    setTimeout(() => root.remove('introducing'), 120)
    // Links must stay accessible if the bundle fails to load
    setTimeout(() => root.remove('starting'), 2000)
  </script>
  <style>${styles.outputFiles[0].text}</style>
  <script defer src="graph.js"></script>
</head>
<body>
  <main aria-label="Jay’s interests, projects and contact links"></main>
</body>
</html>`)
globalThis.window = window
main()

mkdirSync('dist', { recursive: true })
for (const entry of ['CNAME', 'favicon.ico', 'css', 'img', 'fonts', 'js', 'legacy.html']) {
  cpSync(entry, `dist/${entry}`, { recursive: true })
}
await build({
  stdin: { contents: "import { start } from './output/Browser.Interaction/index.js'; start()", resolveDir: process.cwd() },
  bundle: true,
  minify,
  outfile: 'dist/graph.js'
})
cpSync('.spago/p/hylograph-forces-0.2.0/LICENSE', 'dist/hylograph-forces-LICENSE.txt')
writeFileSync('dist/index.html', window.document.toString() + '\n')
