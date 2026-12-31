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
  // Read-only index functions return snapshots, never DOM or Three objects.
  if (typeof value === "function") return key => encode(value(key));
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

// The module and its Three.js dependencies load only for a mounted tree.
class HazelTree extends HTMLElement {
  static observedAttributes = ["data-rpm", "data-home", "data-fullscreen", "data-focus", "data-up", "data-down", "data-trace"];
  #scene;
  #generation = 0;
  #ticket;
  #mount;
  #observer;
  #install = () => {
    if (!this.isConnected || !this.#mount) return;
    const field = this.#panel.querySelector(".tree-install");
    if (!field) return;
    waiting.delete(this.#ticket);
    const ticket = this.#ticket = crypto.randomUUID();
    const current = () => ticket === this.#ticket && this.isConnected;
    waiting.set(ticket, {
      apply: batch => {
        if (current()) this.#scene?.cameraEffects(batch);
      },
      receive: respond => {
        if (!current()) return;
        const request = (c, v) => respond({c, v:encode(v)}).v;
        try {
          const source = request("Build");
          if (source.protocol !== 4 || this.dataset.surface !== "4")
            return this.#error("Incompatible Tree slide");
          this.#scene ??= this.#mount(this);
          this.#scene.configure(request, source);
          this.attributeChangedCallback();
          this.#notice?.remove();
          this.dataset.ready = "";
        } catch (error) {
          console.error(error);
          this.#error("Invalid scene");
        }
      }
    });
    field.value = ticket;
    field.dispatchEvent(new Event("input", {bubbles:true}));
  };
  #panel;
  #fullscreenClick = false;

  // A source edit, undo or restored model must never request fullscreen.
  #onClick = event => {
    if (event.isTrusted) {
      this.#fullscreenClick = Boolean(event.target.closest(".tree-fs"));
    }
  };

  async #toggleFullscreen() {
    if (!this.#panel || !this.#fullscreenClick) return;
    this.#fullscreenClick = false;
    if (!navigator.userActivation.isActive) return;
    try {
      if (document.fullscreenElement === this.#panel) await document.exitFullscreen();
      else if (!document.fullscreenElement) await this.#panel.requestFullscreen();
    } catch (error) {
      console.warn("Fullscreen unavailable", error);
    }
  }

  // Preserve the old editor tab and its unsaved edits on a protocol change.
  #notice;
  #error(message) {
    delete this.dataset.ready;
    this.#scene?.dispose();
    this.#scene = undefined;
    const line = this.#notice ??= document.createElement("aside");
    const link = document.createElement("a");
    link.href = new URL("part9b.html", document.baseURI).href;
    link.target = "_blank";
    link.rel = "noopener";
    link.textContent = "Open the current Tree slide in a new tab";
    line.replaceChildren(message, " ", link);
    this.append(line);
  }

  async connectedCallback() {
    this.#panel = this.closest(".tree-study");
    this.#panel?.addEventListener("click", this.#onClick, true);
    const generation = ++this.#generation;
    try {
      const { mount } = await import(/* @vite-ignore */ new URL("tree.js", document.baseURI).href);
      if (generation !== this.#generation) return;
      this.#mount = mount;
      const use = this.closest("[data-livelit-revision]");
      if (use) {
        this.#observer = new MutationObserver(this.#install);
        this.#observer.observe(use, {attributes:true, attributeFilter:["data-livelit-revision"]});
      }
      this.#install();
      if (revealTree) {
        revealTree = false;
        requestAnimationFrame(() => this.scrollIntoView({ block: "center" }));
      }
      this.attributeChangedCallback();
    } catch (error) {
      if (generation !== this.#generation) return;
      this.#error("Tree unavailable. Check WebGL 2 support.");
      console.error(error);
    }
  }

  attributeChangedCallback(name) {
    if (name === "data-fullscreen") {
      this.#toggleFullscreen();
      return;
    }
    if (!this.#scene) return;
    const {rpm, home, focus, up, down, trace} = this.dataset;
    const state = {rpm:Number(rpm), home:Number(home), focus, up:Number(up), down:Number(down), trace:trace !== "off"};
    if ([state.rpm,state.home,state.up,state.down].every(Number.isSafeInteger)) this.#scene.update(state);
  }

  disconnectedCallback() {
    this.#panel?.removeEventListener("click", this.#onClick, true);
    this.#panel = undefined;
    this.#fullscreenClick = false;
    waiting.delete(this.#ticket);
    this.#observer?.disconnect();
    this.#ticket = this.#mount = undefined;
    ++this.#generation;
    this.#scene?.dispose();
    this.#scene = undefined;
    this.#notice?.remove();
    delete this.dataset.ready;
  }
}

customElements.define("hazel-tree", HazelTree);
