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

globalThis.hazelLoadSurface = async (driver, protocol) => {
  if (driver !== "Tree" || protocol !== 9) throw Error("Incompatible Tree slide");
  const {mount} = await import(/* @vite-ignore */ new URL("tree.js", document.baseURI).href);
  return (root, emit, bindSvg) => {
    if (!root.matches(".tree-study hazel-tree")) throw Error("Missing Tree surface");
    if (revealTree) {
      revealTree = false;
      root.scrollIntoView({block:"center"});
    }
    return mount(root, emit, bindSvg);
  };
};
