// A failed fetch or instantiation rejects the loader's promise before
// OCaml starts. Route it to the page's worker.onerror immediately.
if (typeof self !== "undefined") {
  self.addEventListener("unhandledrejection", event => {
    event.preventDefault();
    throw event.reason;
  });
}
