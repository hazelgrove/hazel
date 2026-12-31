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

const protocol = 7;
const attributes = ["rpm", "home", "focus", "up", "down", "trace"];
const revision = "data-livelit-revision";

customElements.define("hazel-tree", class extends HTMLElement {
  connectedCallback() {
    const panel = this.closest(".tree-study");
    if (!panel) return;
    // A bookmarked older slide may have no recovery markup of its own.
    if (this.dataset.surface !== String(protocol)) {
      const notice = document.createElement("aside");
      const link = Object.assign(document.createElement("a"), {
        href:"part9b.html", target:"_blank", rel:"noopener", textContent:"Open the current Tree slide in a new tab"
      });
      notice.append("Incompatible Tree slide. ", link);
      this.append(notice);
      this.disconnect = () => notice.remove();
      return;
    }
    const lifetime = new AbortController();
    const {signal} = lifetime;
    let ticket, scene, ask;
    const sync = () => {
      const {rpm, home, focus, up, down, trace} = this.dataset;
      if ([rpm, home, up, down].every(n => /^-?\d+$/.test(n) && Number.isSafeInteger(+n)))
        scene?.update({rpm, home, focus, up, down, trace});
    };
    const dispose = () => {
      ask = undefined;
      scene?.dispose();
      scene = undefined;
      delete this.dataset.ready;
    };
    const install = () => {
      const field = panel.querySelector(".tree-install");
      if (signal.aborted || !field) return;
      waiting.delete(ticket);
      ask = undefined;
      const id = ticket = crypto.randomUUID();
      const current = () => !signal.aborted && id === ticket;
      waiting.set(id, {
        apply: batch => { if (current()) scene?.surfaceEffects(batch); },
        receive: async respond => {
          if (!current()) return;
          const notice = this.querySelector("aside");
          try {
            const {mount} = await import(/* @vite-ignore */ new URL("tree.js", document.baseURI).href);
            if (!current()) return;
            ask = (c, v) => respond({c, v}).v;
            const source = ask("Build");
            if (source.protocol !== protocol) throw Error("Incompatible Tree slide");
            scene ??= mount(this, source);
            scene.configure(ask, source);
            sync();
            notice?.toggleAttribute("hidden", true);
            this.dataset.ready = "";
          } catch (error) {
            if (!current()) return;
            console.error(error);
            dispose();
            notice?.toggleAttribute("hidden", false);
          }
        }
      });
      field.value = ticket;
      field.dispatchEvent(new Event("input", {bubbles:true}));
    };
    const changes = new MutationObserver(records =>
      records.some(r => r.attributeName === revision) ? install() : sync());
    this.disconnect = () => {
      lifetime.abort();
      waiting.delete(ticket);
      changes.disconnect();
      dispose();
    };
    panel.addEventListener("click", event => {
      if (!ask || !event.isTrusted || !event.target.closest(".tree-fs") || !navigator.userActivation.isActive) return;
      const active = document.fullscreenElement;
      if (active && active !== panel) return;
      const expand = ask("Fullscreen", active === panel);
      if (expand === !active)
        (expand ? panel.requestFullscreen() : document.exitFullscreen()).catch(console.warn);
    }, {capture:true, signal});
    const use = this.closest("[data-livelit-revision]");
    if (use) changes.observe(use, {attributeFilter:[revision]});
    changes.observe(this, {attributeFilter:attributes.map(k => "data-" + k)});
    // The HTML renderer may still be assembling the panel and its input fields.
    queueMicrotask(install);
    if (revealTree) {
      revealTree = false;
      requestAnimationFrame(() => { if (!signal.aborted) this.scrollIntoView({block:"center"}); });
    }
  }
  disconnectedCallback() { this.disconnect?.(); }
});
