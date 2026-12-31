import { defineConfig, Plugin } from "vite";
import { viteStaticCopy, type Target } from "vite-plugin-static-copy";
import path from "path";

function watchExternalPlugin(filePath: string): Plugin {
  return {
    name: "watch-external",
    configureServer(server) {
      const absPath = path.resolve(filePath);
      server.watcher.add(absPath);

      server.watcher.on("change", changed => {
        if (path.resolve(changed) === absPath) {
          server.environments.client.hot.send({
            type: "full-reload",
            path: "*",
          });
        }
      });
    },
  };
}

// vite-plugin-static-copy 4 always keeps the source's directory structure
// under `dest`; stripBase flattens it so these are served at /hazel.js etc.
const buildOutput = (file: string): Target => ({
  src: `../../../_build/default/src/web/www/${file}`,
  dest: "",
  rename: { stripBase: true },
});

export default defineConfig({
  root: "src/web/www",
  server: {
    port: 8000,
    host: true,
  },
  plugins: [
    viteStaticCopy({
      targets: [
        buildOutput("worker.js"),
        buildOutput("bundled.js"),
        buildOutput("three.js"),
        buildOutput("hazel.js"),
      ],
    }),
    watchExternalPlugin("./_build/default/src/web/www/worker.js"),
    watchExternalPlugin("./_build/default/src/web/www/bundled.js"),
    watchExternalPlugin("./_build/default/src/web/www/three.js"),
    watchExternalPlugin("./_build/default/src/web/www/hazel.js"),
  ],
});
