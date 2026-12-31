let revealTree = new URLSearchParams(location.search).get("scene") === "tree";

// Only the element that asked for a callback can claim it. Requests
// expire on disconnect and cannot be replayed by another instance.
const waiting = new Map();
globalThis.hazelInstallSurface = (ticket, respond) => {
  const receive = waiting.get(ticket);
  waiting.delete(ticket);
  if (receive) queueMicrotask(() => receive(respond));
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
    waiting.set(ticket, respond => {
      if (ticket !== this.#ticket || !this.isConnected) return;
      const request = (c, v) => respond({c, v:encode(v)}).v;
      // Installation runs in a microtask after connectedCallback has returned.
      try {
        if (!this.#scene) {
          this.shadowRoot.replaceChildren();
          this.#scene = this.#mount(this.shadowRoot);
        }
        this.#scene.configure(request);
        this.attributeChangedCallback();
      } catch (error) {
        this.#scene?.dispose();
        this.#scene = undefined;
        this.shadowRoot.textContent = error?.$limit
          ? "Tree exceeded its time or step limit. Edit the slide to retry."
          : "Tree unavailable. Check the scene and WebGL 2 support.";
        console.error(error);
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

  constructor() {
    super();
    this.attachShadow({ mode: "open" });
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
      this.shadowRoot.textContent = "Tree unavailable. Check WebGL 2 support.";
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
    const values = [rpm, up, down].map(Number);
    if (!values.every(Number.isSafeInteger)) return;
    this.#scene.update(values[0], home, focus, values[1], values[2], trace !== "off");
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
    this.shadowRoot.replaceChildren();
  }
}

customElements.define("hazel-tree", HazelTree);
