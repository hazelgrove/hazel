// A headless Chromium over its DevTools protocol, without any package.
"use strict";
const { spawn } = require("child_process");
const { mkdtempSync } = require("fs");
const { tmpdir } = require("os");
const { join } = require("path");

// The browser, on a profile of its own. No flag touches the size of the stack.
async function launch() {
  const profile = mkdtempSync(join(tmpdir(), "hazel-depth-profile-"));
  const child = spawn(
    process.env.CHROMIUM || "chromium",
    ["--headless=new", "--no-sandbox", "--disable-gpu", "--no-first-run",
      "--remote-debugging-port=0", "--window-size=1200,900",
      `--user-data-dir=${profile}`, "about:blank"],
    { stdio: ["ignore", "ignore", "pipe"] });
  const url = await new Promise((resolve, reject) => {
    let log = "";
    child.stderr.on("data", data => {
      log += data;
      const found = /DevTools listening on (\S+)/.exec(log);
      if (found) resolve(found[1]);
    });
    child.on("exit", code => reject(new Error(`chromium: exit ${code}\n${log}`)));
    child.on("error", reject);
  });
  const socket = new WebSocket(url);
  await new Promise((resolve, reject) => {
    socket.onopen = resolve;
    socket.onerror = reject;
  });
  let last = 0;
  const waiting = new Map();
  const listeners = [];
  socket.onmessage = ({ data }) => {
    const message = JSON.parse(data);
    if (message.id === undefined) {
      listeners.forEach(listener => listener(message));
      return;
    }
    const { resolve, reject } = waiting.get(message.id);
    waiting.delete(message.id);
    if (message.error) reject(new Error(message.error.message));
    else resolve(message.result);
  };
  const send = (method, params = {}, sessionId) =>
    new Promise((resolve, reject) => {
      last += 1;
      waiting.set(last, { resolve, reject });
      socket.send(JSON.stringify({ id: last, method, params, sessionId }));
    });

  // A new tab: its `run` awaits an expression, its `send` is for the rest.
  const open = async url => {
    const { targetId } = await send("Target.createTarget", { url: "about:blank" });
    const { sessionId } =
      await send("Target.attachToTarget", { targetId, flatten: true });
    const tab = {
      logs: [],
      send: (method, params) => send(method, params, sessionId),
      run: async expression => {
        const { result, exceptionDetails } = await tab.send("Runtime.evaluate",
          { expression, awaitPromise: true, returnByValue: true });
        if (exceptionDetails) {
          throw new Error(exceptionDetails.exception?.description
            ?? exceptionDetails.text);
        }
        return result.value;
      },
      close: () => send("Target.closeTarget", { targetId }),
    };
    listeners.push(message => {
      if (message.sessionId === sessionId
        && message.method === "Runtime.consoleAPICalled") {
        tab.logs.push(message.params.args.map(a => a.value ?? a.description).join(" "));
      }
    });
    await tab.send("Runtime.enable");
    await tab.send("Page.enable");
    await tab.send("Page.navigate", { url });
    return tab;
  };
  const close = () => {
    child.removeAllListeners("exit");
    socket.close();
    child.kill();
  };
  return { open, close };
}

module.exports = { launch };
