
// This file is bundled into bundle.js as part of the build process.
import {NinjaKeys} from 'ninja-keys';
import hotkeys from 'hotkeys-js'
import Algebrite from 'algebrite';
window.Algebrite = Algebrite;

// Capture before the menu, palette, page and individual key handlers.
// Leave the default action to the IME, including keys at the boundaries
// where browsers can report 229 before they set isComposing.
const composing = new WeakMap();

// virtual_dom sets every controlled field's value on every redraw, even
// when the model has not changed. While the browser owns the candidate,
// skip only that write. Keep the hook for other properties (WebUtil).
if (window.SoftSetHook) {
  const set = window.SoftSetHook.prototype.hook;
  window.SoftSetHook.prototype.hook = function (node, name) {
    if (name === "value" && composing.has(node)) return;
    return set.call(this, node, name);
  };
}

// A trailing input can also lack an inputType (Chromium does not
// recognize insertFromComposition). Match it only until the next edit.
const committed = new WeakMap();
// In a shadow tree (palette search), target is the host.
const field = event => event.composedPath?.()[0] || event.target;
const codeInput = target => target.classList?.contains("code-editor-input");
function compositionKey(event) {
  const target = field(event);
  if (event.type === "keydown") committed.delete(target);
  if (event.isComposing || event.keyCode === 229 || composing.has(target))
    event.stopImmediatePropagation();
}
document.addEventListener("keydown", compositionKey, true);
document.addEventListener("keyup", compositionKey, true);

document.addEventListener("compositionstart", event => {
  const target = field(event);
  committed.delete(target);
  const {value, selectionStart, selectionEnd, selectionDirection} = target;
  composing.set(target, {value, selectionStart, selectionEnd, selectionDirection, first: true});
  target.setAttribute("data-composing", "");
}, true);

// Hazel moves the caret on pointerdown, before the default focus change.
// Let the browser finish the code candidate at the old selection first.
document.addEventListener("pointerdown", event => {
  const input = document.activeElement;
  if (!composing.has(input) || !codeInput(input)) return;
  const problemJump = event.target.closest(".problem-nav-btn");
  if (!problemJump && !event.target.closest(".code-editor")) return;
  input.blur();
  // The Problems arrows cancel pointerdown to keep keyboard focus in code.
  if (problemJump) input.focus({preventScroll: true});
}, true);

// Only the first beforeinput records the selection for Undo. Revisions
// belong to the native field, including a final input before compositionend.
document.addEventListener("beforeinput", event => {
  const target = field(event);
  const state = composing.get(target);
  if (!state) {
    if (event.inputType) committed.delete(target);
    return;
  }
  if (!state.first) event.stopImmediatePropagation();
  state.first = false;
}, true);

document.addEventListener("input", event => {
  const target = field(event);
  if (composing.has(target) || event.isComposing) {
    event.stopImmediatePropagation();
    return;
  }
  const previous = committed.get(target);
  committed.delete(target);
  if (event.inputType === "insertFromComposition" ||
      event.inputType === "insertCompositionText" ||
      (previous && previous === target.value)) {
    event.stopImmediatePropagation();
    if (codeInput(target)) target.value = "";
  }
}, true);

function finishComposition(target, data) {
  const state = composing.get(target);
  if (!state) return;
  composing.delete(target);
  target.removeAttribute("data-composing");
  if (state.value === undefined) return;
  if (!data) {
    if (target.value !== state.value) target.value = state.value;
    if (state.selectionStart != null)
      target.setSelectionRange(state.selectionStart, state.selectionEnd, state.selectionDirection);
    return;
  }
  // Code has a transient field. Other text boxes hold their whole value,
  // with the browser's replacement and caret already in place.
  if (codeInput(target)) target.value = data;
  const value = target.value;
  if (value !== state.value) {
    target.dispatchEvent(new InputEvent("input", {bubbles: true, data, inputType: "insertText"}));
    committed.set(target, value);
  }
}
document.addEventListener("compositionend", e => finishComposition(field(e), e.data), true);
document.addEventListener("blur", event => {
  const target = field(event);
  committed.delete(target);
  finishComposition(target, "");
}, true);

// ninja-keys leaves focus nowhere when it closes: hand it back to whatever
// had it when the palette opened, unless the chosen action moved it.
const ninjaOpen = NinjaKeys.prototype.open;
const ninjaClose = NinjaKeys.prototype.close;
NinjaKeys.prototype.open = function (...args) {
  // The browser check in index.html covers the page with a modal on an
  // unsupported browser; the palette must not open behind it.
  if (window.__hazelBrowserBlocked) return;
  if (!this.visible) this._returnFocus = document.activeElement;
  return ninjaOpen.apply(this, args);
};
NinjaKeys.prototype.close = function (...args) {
  const prev = this._returnFocus;
  this._returnFocus = null;
  const result = ninjaClose.apply(this, args);
  if (prev && prev.isConnected && document.activeElement === this)
    prev.focus({ preventScroll: true });
  return result;
};

// This is the default behavior for the hotkeys module but I'm overriding it for the
// ninja-keys command palette (which lives inside a shadow DOM).
hotkeys.filter = event => {
  // While index.html's browser-check modal is up, no shortcut may fire:
  // ninja-keys binds its own (e.g. Ctrl+K) independently of Main.re, which
  // has not booted yet.
  if (window.__hazelBrowserBlocked) return false;
  // composedPath() lets us see the original target even when the event has been
  // retargeted across a shadow DOM boundary (e.g. the <input> inside ninja-keys).
  const path = typeof event.composedPath === 'function' ? event.composedPath() : [];
  const target = event.target || event.srcElement;
  const { tagName } = target;

  // When the event originates inside the ninja-keys command palette, only let
  // its own navigation/close keys through. This stops globally-registered action
  // hotkeys (e.g. Cmd+A for "Select All") from firing while the user is typing
  // in the palette's search box, while still letting Esc close the palette and
  // the arrow/enter keys navigate it.
  const inNinjaKeys = path.some(el => el && el.tagName === 'NINJA-KEYS');
  if (inNinjaKeys) {
    return ['Escape', 'Enter', 'ArrowUp', 'ArrowDown', 'Backspace', 'Tab'].includes(event.key);
  }

  // The user's keys for Undo and Redo work in the text of a projector and on a
  // dropdown (NinjaKeys.accepts), but the key that opens the palette does not:
  // Ctrl+K edits text on a Mac. The classes here are those of
  // JsUtil.text_projector_selector.
  if (target.closest?.('.text-projector-input, .cp-text, select')) {
    const opensPalette = (event.metaKey || event.ctrlKey)
      && !event.shiftKey && !event.altKey && event.key.toLowerCase() === 'k';
    return !opensPalette;
  }

  // The code input is the editor's keyboard target, including shortcuts.
  if (codeInput(target)) return true;
  let flag = true;
  const isInput = tagName === 'INPUT' && !['checkbox', 'radio', 'range', 'button', 'file', 'reset', 'submit', 'color'].includes(target.type);
  // ignore: isContentEditable === 'true', <input> and <textarea> when readOnly state is false, <select>
  if (
    target.isContentEditable
    || ((isInput || tagName === 'TEXTAREA' || tagName === 'SELECT') && !target.readOnly)
  ) {
    flag = false;
  }
  return flag;
  };

// Different key names in a hand-written slide (e.g. Enter and Return)
// can match the same native event even after resolving duplicate chords.
const handledShortcuts = new WeakSet();

// ninja-keys binds a hotkeys-js handler for every hotkeyed action each time
// `data` is set, which is on every render, and never releases it (#2586).
// Unbinding is no way out: hotkeys-js keeps an empty record for each handler it
// unbinds and goes through them all on the next (un)binding of that key. So this
// `update` binds each key once, the first time an action has it, to a handler
// that looks up which actions have that key now.
NinjaKeys.prototype.update = function (changedProperties) {
  if (changedProperties.has('data')) {
    this._flatData = this._flattern(this.data);
    if (!this.disableHotkeys) {
      this._boundKeys ??= new Set();
      for (const hotkey of this._flatData.flatMap(a => [a.hotkey, a.alias])) {
        if (!hotkey || this._boundKeys.has(hotkey)) continue;
        this._boundKeys.add(hotkey);
        hotkeys(hotkey, (event) => {
          // The palette's own keys go through hotkeys.filter while it is
          // open, and one of them, Shift+Tab, is also an action's hotkey.
          if (this.visible || handledShortcuts.has(event)) return;
          for (const action of this._flatData) {
            if ((action.hotkey !== hotkey && action.alias !== hotkey) || !action.accepts(event)) continue;
            handledShortcuts.add(event);
            event.preventDefault();
            if (action.handler) action.handler(action);
            return;
          }
        });
      }
    }
  }
  Object.getPrototypeOf(NinjaKeys.prototype).update.call(this, changedProperties);
};

// hotkeys-js runs a hotkey only if it thinks no other key is down, but misses
// some releases: macOS reports none while Cmd is held, so Cmd+S right after
// Cmd+D would do nothing. Every binding clears its list of keys that are down,
// and one that names no key does nothing else. Clear it before each key press;
// the modifiers are read from the event itself.
document.addEventListener('keydown', () => hotkeys(''), true);
