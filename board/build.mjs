// Bundle src/ into ONE self-contained HTML file (JS, CSS and piece SVGs
// inlined) at ../lib/pygn-board.html, so package users need no Node.
import { build } from 'esbuild';
import { readFileSync, writeFileSync, mkdirSync } from 'node:fs';
import { dirname, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const here = dirname(fileURLToPath(import.meta.url));
const out = resolve(here, '../lib/pygn-board.html');

const js = await build({
  entryPoints: [resolve(here, 'src/main.ts')],
  bundle: true,
  minify: true,
  write: false,
  format: 'iife',
  target: 'safari15',
  loader: { '.svg': 'text' },
});
const css = readFileSync(resolve(here, 'src/style.css'), 'utf8');
const template = readFileSync(resolve(here, 'src/index.html'), 'utf8');

// WHY: a literal "</script" inside the inlined JS would end the script
// element early; escape it so the bundle can never break the page.
const script = js.outputFiles[0].text.replace(/<\/script/gi, '<\\/script');

// WHY: function replacers, because string replacements interpret "$&" etc.
const html = template
  .replace('<!--STYLE-->', () => `<style>\n${css}</style>`)
  .replace('<!--SCRIPT-->', () => `<script>\n${script}</script>`);

mkdirSync(dirname(out), { recursive: true });
writeFileSync(out, html);
console.log(`wrote ${out} (${html.length} bytes)`);
