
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

const fieldSelector = '.text-projector-input, .cp-text, select';
const inField = target => !!target?.closest?.(fieldSelector);

// Suppress only the palette-opening hotkey inside projector text fields and
// dropdowns (Ctrl+K edits text on a Mac), keeping the chord eligible if the
// user assigned Undo or Redo to it.
const ninjaRegister = NinjaKeys.prototype._registerInternalHotkeys;
if (ninjaRegister) {
  NinjaKeys.prototype._registerInternalHotkeys = function () {
    const openHotkey = this.openHotkey;
    this.openHotkey = '';
    try {
      ninjaRegister.call(this);
    } finally {
      this.openHotkey = openHotkey;
    }
    if (openHotkey) {
      hotkeys(openHotkey, (event) => {
        if (inField(event.target || event.srcElement)) return;
        event.preventDefault();
        this.visible ? this.close() : this.open();
      });
    }
  };
}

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
  // dropdown (NinjaKeys.accepts). The classes here are those of
  // JsUtil.text_projector_selector.
  if (inField(target)) {
    return true;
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
