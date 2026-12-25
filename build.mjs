import { cpSync, mkdirSync, writeFileSync } from 'node:fs'
import { parseHTML } from 'linkedom'
import { main } from './output/Main/index.js'

// Run the same Hylograph DOM interpreter used in a browser, once at build time.
const { window } = parseHTML(`<!doctype html>
<!-- Generated with npm run build. Edit src/ and build.mjs. -->
<html lang="en">
<head>
  <meta charset="utf-8">
  <meta name="viewport" content="width=device-width, initial-scale=1">
  <title>Jay · Projects and interests</title>
  <link rel="icon" href="img/refresh.png">
  <link rel="stylesheet" href="css/graph.css">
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
writeFileSync('dist/index.html', html)
