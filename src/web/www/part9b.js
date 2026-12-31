let revealTree = new URLSearchParams(location.search).get("scene") === "tree";

// Only the element that asked for a callback can claim it. Requests
// expire on disconnect and cannot be replayed by another instance.
const waiting = new Map();
globalThis.hazelInstallSurface = (ticket, respond) => {
  const receive = waiting.get(ticket);
  waiting.delete(ticket);
  if (receive) queueMicrotask(() => receive(respond));
};

// The module and its Three.js dependencies load only for a mounted tree.
class HazelTree extends HTMLElement {
  static observedAttributes = ["data-rpm", "data-home", "data-scene", "data-fullscreen", "data-focus", "data-up", "data-down", "data-trace"];
  #scene;
  #generation = 0;
  #ticket;
  #mount;
  #install = () => {
    if (!this.isConnected || !this.#mount) return;
    const field = this.#panel.querySelector(".tree-install");
    if (!field) return;
    waiting.delete(this.#ticket);
    const ticket = this.#ticket = crypto.randomUUID();
    waiting.set(ticket, respond => {
      if (ticket !== this.#ticket || !this.isConnected) return;
      const request = (c, v) => {
        if (v && Object.getPrototypeOf(v) === Object.prototype) {
          const tuple = Object.assign(Object.values(v), v);
          Object.defineProperty(tuple, "$l", {value:Object.keys(v)});
          v = tuple;
        }
        return respond({c, v}).v;
      };
      if (!this.#scene) this.#scene = this.#mount(this.shadowRoot);
      this.#scene.configure(request);
      this.attributeChangedCallback();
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
    if (name === "data-scene" && this.#mount) {
      queueMicrotask(this.#install);
      return;
    }
    if (!this.#scene) return;
    const rpm = Number(this.dataset.rpm);
    this.#scene.update(Number.isFinite(rpm) ? Math.max(0, Math.min(8, rpm)) : 0, this.dataset.home, this.dataset.scene, this.dataset.focus, Number(this.dataset.up), Number(this.dataset.down), this.dataset.trace !== "off");
  }

  disconnectedCallback() {
    this.#panel?.removeEventListener("click", this.#onClick, true);
    this.#panel = undefined;
    this.#fullscreenClick = false;
    waiting.delete(this.#ticket);
    this.#ticket = this.#mount = undefined;
    ++this.#generation;
    this.#scene?.dispose();
    this.#scene = undefined;
    this.shadowRoot.replaceChildren();
  }
}

customElements.define("hazel-tree", HazelTree);
