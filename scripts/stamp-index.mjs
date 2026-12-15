// After `shadow-cljs release app`, point public/index.html at the build's
// hashed main file and give the stylesheet a version, so browsers load the
// new site after a deploy instead of a cached copy. Run in CI only: it
// edits index.html in place.
import { readFileSync, writeFileSync, readdirSync } from "node:fs";
import { createHash } from "node:crypto";

const dir = "public";
const js = readdirSync(`${dir}/js`);
const main = js.find((f) => /^main\.[0-9A-Za-z]+\.js$/.test(f));
const scripting = js.find((f) => /^scripting\.[0-9A-Za-z]+\.js$/.test(f));
const editor = js.find((f) => /^editor\.[0-9A-Za-z]+\.js$/.test(f));
if (!main || !scripting || !editor) {
  console.error("No hashed main, scripting and editor files in public/js:", js);
  process.exit(1);
}

const css = readFileSync(`${dir}/css/style.css`);
const cssVersion = createHash("sha256").update(css).digest("hex").slice(0, 8);

const page = `${dir}/index.html`;
const before = readFileSync(page, "utf8");
const after = before
  .replace('src="js/main.js"', `src="js/${main}"`)
  .replace('href="css/style.css"', `href="css/style.css?v=${cssVersion}"`);
if (!after.includes(main) || !after.includes(cssVersion)) {
  console.error("index.html doesn't reference js/main.js and css/style.css as expected");
  process.exit(1);
}
writeFileSync(page, after);
console.log(`index.html now loads js/${main} and css/style.css?v=${cssVersion} (lazy modules: ${scripting}, ${editor})`);
