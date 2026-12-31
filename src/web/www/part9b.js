let revealTree = new URLSearchParams(location.search).get("scene") === "tree";

// Only the element that asked for a callback can claim it. Requests
// expire on disconnect and cannot be replayed by another instance.
const waiting = new Map();
globalThis.hazelInstallSurface = (ticket, respond) => {
  const surface = waiting.get(ticket);
  waiting.delete(ticket);
  if (!surface) return;
  queueMicrotask(() => surface.receive(respond));
  return surface.apply;
};

// Convert the adapter's data to the JIT representation of records,
// variants and lists. No host objects cross the boundary.
function encode(value) {
  if (!value || typeof value !== "object" || Array.isArray(value)) return value;
  if (Object.hasOwn(value, "c")) return {c:value.c, v:encode(value.v)};
  if (Object.hasOwn(value, "h") && Object.hasOwn(value, "t")) {
    return {h:encode(value.h), t:encode(value.t)};
  }
  const keys = Object.keys(value);
  const tuple = keys.map(k => encode(value[k]));
  keys.forEach((key,i) => { tuple[key] = tuple[i]; });
  Object.defineProperty(tuple, "$l", {value:keys});
  return tuple;
}

// The lifetime of the connection also bounds outstanding imports and tickets.
customElements.define("hazel-tree", class extends HTMLElement {
  connectedCallback() {
    const panel = this.closest(".tree-study");
    if (!panel) return;
    const lifetime = new AbortController();
    const {signal} = lifetime;
    let ticket, scene, notice;
    const fail = message => {
      delete this.dataset.ready;
      scene?.dispose();
      scene = undefined;
      notice ??= document.createElement("aside");
      const link = document.createElement("a");
      link.href = "part9b.html";
      link.target = "_blank";
      link.rel = "noopener";
      link.textContent = "Open the current Tree slide in a new tab";
      notice.replaceChildren(message, " ", link);
      this.append(notice);
    };
    const sync = () => {
      const {rpm, home, focus, up, down, trace} = this.dataset;
      const values = [rpm, home, up, down].map(Number);
      if (values.every(Number.isSafeInteger))
        scene?.update({rpm:+rpm, home:+home, focus, up:+up, down:+down, trace:trace === "on"});
    };
    const install = () => {
      const field = panel.querySelector(".tree-install");
      if (signal.aborted || !field) return;
      waiting.delete(ticket);
      const id = ticket = crypto.randomUUID();
      const current = () => !signal.aborted && id === ticket;
      waiting.set(id, {
        apply: batch => { if (current()) scene?.surfaceEffects(batch); },
        async receive(respond) {
          try {
            const {mount} = await import(/* @vite-ignore */ new URL("tree.js", document.baseURI).href);
            if (!current()) return;
            const ask = (c, v) => respond({c, v:encode(v)}).v;
            const source = ask("Build");
            if (source.protocol !== 6) return fail("Incompatible Tree slide");
            scene ??= mount(root);
            scene.configure(ask, source);
            sync();
            notice?.remove();
            root.dataset.ready = "";
          } catch (error) {
            if (!current()) return;
            console.error(error);
            fail("Tree unavailable. Check the scene and WebGL 2 support.");
          }
        }
      });
      field.value = ticket;
      field.dispatchEvent(new Event("input", {bubbles:true}));
    };
    const root = this;
    const revision = new MutationObserver(install);
    const changes = new MutationObserver(sync);
    this.disconnect = () => {
      lifetime.abort();
      waiting.delete(ticket);
      revision.disconnect();
      changes.disconnect();
      scene?.dispose();
      notice?.remove();
      delete this.dataset.ready;
    };
    if (this.dataset.surface !== "6") return fail("Incompatible Tree slide");
    // Only a trusted activation of the slide's button may request fullscreen.
    panel.addEventListener("click", async event => {
      if (!event.isTrusted || !event.target.closest(".tree-fs") || !navigator.userActivation.isActive) return;
      try {
        if (document.fullscreenElement === panel) await document.exitFullscreen();
        else if (!document.fullscreenElement) await panel.requestFullscreen();
      } catch (error) {
        console.warn("Fullscreen unavailable", error);
      }
    }, {capture:true, signal});
    const use = this.closest("[data-livelit-revision]");
    if (use) revision.observe(use, {attributeFilter:["data-livelit-revision"]});
    changes.observe(this, {attributeFilter:["data-rpm","data-home","data-focus","data-up","data-down","data-trace"]});
    // The HTML renderer may still be assembling the panel and its input fields.
    queueMicrotask(install);
    if (revealTree) {
      revealTree = false;
      requestAnimationFrame(() => this.scrollIntoView({block:"center"}));
    }
  }
  disconnectedCallback() { this.disconnect?.(); }
});
