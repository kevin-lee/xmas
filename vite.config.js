import { defineConfig } from "vite";
import scalaJSPlugin from "@scala-js/vite-plugin-scalajs";

export default defineConfig({
  plugins: [scalaJSPlugin({ projectID: "web" })],
  // Relative base: the site works at the custom domain and at the GitHub Pages project path.
  base: "./",
  publicDir: "static/public",
  build: { outDir: "dist", minify: "esbuild" },
});
