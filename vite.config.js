import { defineConfig } from "vite";
import scalaJSPlugin from "@scala-js/vite-plugin-scalajs";

export default defineConfig({
  // The plugin runs `sbt` to link the Scala.js project `web`. `.sbtopts` has `--server`, because the
  // plugin reads the last line of the sbt output, and the sbt 2 client prints a control code there.
  plugins: [scalaJSPlugin({ projectID: "web" })],
  // Relative base: the site works at the root of the custom domain (static/public/CNAME) and at the
  // GitHub Pages project path. The routes are in the hash, so the document path does not change.
  base: "./",
  publicDir: "static/public",
  build: { outDir: "dist" },
});
