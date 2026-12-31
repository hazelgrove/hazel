let revealTree = new URLSearchParams(location.search).get("scene") === "tree";

// The module and its Three.js dependencies load only for a mounted tree.
class HazelTree extends HTMLElement {
  static observedAttributes = ["data-rpm", "data-home", "data-scene"];
  #scene;
  #generation = 0;

  constructor() {
    super();
    this.attachShadow({ mode: "open" });
  }

  async connectedCallback() {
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

  attributeChangedCallback() {
    if (!this.#scene) return;
    const rpm = Number(this.dataset.rpm);
    this.#scene.update(Number.isFinite(rpm) ? Math.max(0, Math.min(8, rpm)) : 0, this.dataset.home, this.dataset.scene);
  }

  disconnectedCallback() {
    ++this.#generation;
    this.#scene?.dispose();
    this.#scene = undefined;
    this.shadowRoot.replaceChildren();
  }
}

customElements.define("hazel-tree", HazelTree);
