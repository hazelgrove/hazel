let revealTree = new URLSearchParams(location.search).get("scene") === "tree";

// The module and its Three.js dependencies load only for a mounted tree.
class HazelTree extends HTMLElement {
  static observedAttributes = ["data-rpm", "data-home", "data-scene", "data-fullscreen", "data-focus", "data-up", "data-down", "data-trace"];
  #scene;
  #generation = 0;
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
      this.#scene = mount(this.shadowRoot);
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
    const rpm = Number(this.dataset.rpm);
    this.#scene.update(Number.isFinite(rpm) ? Math.max(0, Math.min(8, rpm)) : 0, this.dataset.home, this.dataset.scene, this.dataset.focus, Number(this.dataset.up), Number(this.dataset.down), this.dataset.trace !== "off");
  }

  disconnectedCallback() {
    this.#panel?.removeEventListener("click", this.#onClick, true);
    this.#panel = undefined;
    this.#fullscreenClick = false;
    ++this.#generation;
    this.#scene?.dispose();
    this.#scene = undefined;
    this.shadowRoot.replaceChildren();
  }
}

customElements.define("hazel-tree", HazelTree);
