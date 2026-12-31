let revealTree = new URLSearchParams(location.search).get("scene") === "tree";

// Older bookmarks used hidden input fields and have no surface hook.
customElements.define("hazel-tree", class extends HTMLElement {
  connectedCallback() {
    if (this.dataset.surface === "9" || this.notice) return;
    this.notice = document.createElement("aside");
    this.notice.append("Incompatible Tree slide. ", Object.assign(document.createElement("a"), {
      href:"part9b.html", target:"_blank", rel:"noopener", textContent:"Open the current Tree slide in a new tab"
    }));
    this.append(this.notice);
  }
});

globalThis.hazelMountSurface = (root, driver, protocol, emit) => {
  const panel = root.closest(".tree-study");
  if (driver !== "Tree" || protocol !== 9 || !panel || !root.matches("hazel-tree"))
    throw Error("Incompatible Tree slide");
  const lifetime = new AbortController();
  let scene, ask, latest, generation = 0;
  const dispose = () => {
    ask = undefined;
    scene?.dispose();
    scene = undefined;
    delete root.dataset.ready;
  };
  panel.addEventListener("click", event => {
    if (!ask || !event.isTrusted || !event.target.closest(".tree-fs") || !navigator.userActivation.isActive) return;
    const active = document.fullscreenElement;
    if (active && active !== panel) return;
    const expand = ask("Fullscreen", active === panel);
    if (expand === !active)
      (expand ? panel.requestFullscreen() : document.exitFullscreen()).catch(console.warn);
  }, {capture:true, signal:lifetime.signal});
  if (revealTree) {
    revealTree = false;
    root.scrollIntoView({block:"center"});
  }
  return {
    bindings: () => scene?.bindings,
    deliver: batch => scene?.surfaceEffects(batch),
    async configure(respond) {
      const revision = ++generation;
      ask = undefined;
      try {
        const {mount} = await import(/* @vite-ignore */ new URL("tree.js", document.baseURI).href);
        if (revision !== generation) return;
        ask = (c, v) => respond({c, v}).v;
        const source = ask("Build");
        if (source.protocol !== protocol) throw Error("Incompatible Tree slide");
        scene ??= mount(root, source, emit);
        scene.configure(ask, source);
        scene.update(latest);
        root.dataset.ready = "";
      } catch (error) {
        if (revision !== generation) return;
        console.error(error);
        dispose();
        root.dataset.surfaceError = "unavailable";
      }
    },
    update(snapshot) {
      latest = snapshot;
      if (ask) scene.update(latest);
    },
    destroy() {
      ++generation;
      lifetime.abort();
      dispose();
    }
  };
};
