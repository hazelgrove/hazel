
// This file is bundled into bundle.js as part of the build process.
import {NinjaKeys} from 'ninja-keys';
import hotkeys from 'hotkeys-js'
import Algebrite from 'algebrite';
window.Algebrite = Algebrite;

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

// One keydown belongs to the palette or to one action, even across listeners.
const handledShortcuts = new WeakSet();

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
    // Enter can close the palette before the action listeners see this event.
    handledShortcuts.add(event);
    return ['Escape', 'Enter', 'ArrowUp', 'ArrowDown', 'Backspace', 'Tab'].includes(event.key);
  }

  // ninja-keys opens the palette by key code, even when KeyK types л.
  // Reserve that event before the wildcard can run a literal shortcut.
  const opensPalette = Boolean(event.metaKey) !== Boolean(event.ctrlKey)
    && !event.shiftKey && !event.altKey
    && (event.keyCode || event.which || event.charCode) === 75;
  if (opensPalette) handledShortcuts.add(event);

  // The user's keys for Undo and Redo work in the text of a projector and on a
  // dropdown (NinjaKeys.accepts), but the key that opens the palette does not:
  // Ctrl+K edits text on a Mac. The classes here are those of
  // JsUtil.text_projector_selector.
  if (target.closest?.('.text-projector-input, .cp-text, select')) {
    return !opensPalette;
  }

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

// hotkeys-js parses some symbols as patterns and guesses keyCode from
// character codes for others (e.g. ! becomes PageUp). Match symbols and
// non-ASCII characters literally. ⇪ is the library's named CapsLock alias.
const literalKey = /[^a-zA-Z0-9⇪]$/u;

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
      const keys = this._flatData.flatMap(a => [a.hotkey, a.alias])
        .map(key => literalKey.test(key) ? '*' : key);
      if (this.data.mac) keys.push('*');
      for (const hotkey of keys) {
        if (!hotkey || this._boundKeys.has(hotkey)) continue;
        this._boundKeys.add(hotkey);
        hotkeys(hotkey, (event) => {
          // The palette's own keys go through hotkeys.filter while it is
          // open, and one of them, Shift+Tab, is also an action's hotkey.
          if (this.visible || handledShortcuts.has(event)) return;
          let chord = hotkey;
          if (hotkey === '*') {
            const option = this.data.mac && event.altKey;
            if (!option && !literalKey.test(event.key)) return;
            chord = this.data.characterChord(event);
            if (!chord) return;
            // The wildcard runs first. An Option character must never
            // fall through to an unrelated keyCode on a different layout.
            if (option) handledShortcuts.add(event);
          }
          for (const action of this._flatData) {
            // Match the recorder's String.lowercase and the resolver's
            // String.Caseless: only ASCII folds. В and в are distinct keys.
            const matches = action.hotkey === chord || (hotkey === '*'
              ? action.hotkey?.replace(/[A-Z]/g, c => c.toLowerCase()) === chord
              : action.alias === chord);
            if (!matches || !action.accepts(event)) continue;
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
