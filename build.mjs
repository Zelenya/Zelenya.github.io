import { cpSync, mkdirSync, writeFileSync } from 'node:fs'
import { build } from 'esbuild'
import { parseHTML } from 'linkedom'
import { main } from './output/Main/index.js'

const { window } = parseHTML(`<!doctype html>
<!-- Edit src/ and build.mjs, then run npm run build -->
<html lang="en">
<head>
  <meta charset="utf-8">
  <meta name="viewport" content="width=device-width, initial-scale=1">
  <title>Jay · Projects and interests</title>
  <link rel="icon" href="img/refresh.png">
  <link rel="stylesheet" href="css/graph.css">
  <script defer src="graph.js"></script>
</head>
<body>
  <main aria-label="Jay’s interests, projects and contact links"></main>
</body>
</html>`)
globalThis.window = window
main()

const html = window.document.toString()
  .replaceAll(/<(svg |ul>|\/svg>|\/ul>)/g, '\n    <$1')
  .replaceAll(/<(line |li )/g, '\n      <$1')
  .replace('</main>', '\n  </main>') + '\n'
mkdirSync('dist', { recursive: true })
for (const entry of ['CNAME', 'favicon.ico', 'css', 'img', 'fonts', 'js', 'legacy.html']) {
  cpSync(entry, `dist/${entry}`, { recursive: true })
}
await build({
  stdin: { contents: "import { start } from './output/Browser.Interaction/index.js'; start()", resolveDir: process.cwd() },
  bundle: true,
  minify: !process.argv.includes('--dev'),
  outfile: 'dist/graph.js'
})
cpSync('.spago/p/hylograph-forces-0.2.0/LICENSE', 'dist/hylograph-forces-LICENSE.txt')
writeFileSync('dist/index.html', html)
