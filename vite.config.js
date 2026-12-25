import { defineConfig } from "vite";
import scalaJSPlugin from "@scala-js/vite-plugin-scalajs";

// Each browser that can draw the room can read WOFF2. Without the older WOFF files, the site has half as many font files.
const onlyWoff2 = {
  name: "only-woff2",
  enforce: "post",
  generateBundle(_, bundle) {
    for (const [name, file] of Object.entries(bundle)) {
      if (name.endsWith(".woff")) delete bundle[name];
      else if (name.endsWith(".css"))
        file.source = file.source.toString().replace(/,\s*url\([^)]*\.woff\)\s*format\((["']?)woff\1\)/g, "");
    }
  },
};

export default defineConfig({
  plugins: [scalaJSPlugin({ projectID: "web" }), onlyWoff2],
  // Relative base: the site works at the custom domain and at the GitHub Pages project path.
  base: "./",
  publicDir: "static/public",
  build: {
    outDir: "dist",
    minify: "esbuild",
    // `gift.html` is the page of the links in the test of the links (see README.md).
    rolldownOptions: { input: ["index.html", "gift.html"] },
  },
});
