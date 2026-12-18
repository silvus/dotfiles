// Insert date: type the current date/time on a shortcut (Wayland, no dependencies).
// Enable: gnome-extensions enable insert-date@silvus (log out/in first on Wayland)
// Logs:   journalctl --user -f -o cat /usr/bin/gnome-shell

import GLib from 'gi://GLib';
import Clutter from 'gi://Clutter';
import Meta from 'gi://Meta';
import Shell from 'gi://Shell';
import * as Main from 'resource:///org/gnome/shell/ui/main.js';
import {Extension} from 'resource:///org/gnome/shell/extensions/extension.js';

// Shortcut -> GLib.DateTime format
const BINDINGS = {
    '<Super>d': '%Y-%m-%d',
    '<Super>t': '%H:%M',
};

// Wait for these modifiers to be released before typing,
// otherwise the text is sent as Super+2, Super+0...
const HELD_MASK =
    Clutter.ModifierType.SUPER_MASK |
    Clutter.ModifierType.MOD4_MASK |
    Clutter.ModifierType.SHIFT_MASK |
    Clutter.ModifierType.CONTROL_MASK |
    Clutter.ModifierType.MOD1_MASK;
const POLL_MS = 20;
const MAX_WAIT_MS = 2000;

export default class InsertDateExtension extends Extension {
    enable() {
        const seat = Clutter.get_default_backend().get_default_seat();
        this._keyboard = seat.create_virtual_device(Clutter.InputDeviceType.KEYBOARD_DEVICE);
        this._actions = new Map(); // action id -> format
        this._timeoutId = 0;

        for (const [accel, format] of Object.entries(BINDINGS)) {
            const action = global.display.grab_accelerator(accel, Meta.KeyBindingFlags.NONE);
            if (action === Meta.KeyBindingAction.NONE) {
                console.warn(`[insert-date] cannot grab ${accel} (already used by another shortcut?)`);
                continue;
            }
            Main.wm.allowKeybinding(
                Meta.external_binding_name_for_action(action),
                Shell.ActionMode.NORMAL | Shell.ActionMode.OVERVIEW);
            this._actions.set(action, format);
        }

        this._signalId = global.display.connect('accelerator-activated', (_display, action) => {
            const format = this._actions.get(action);
            if (format)
                this._typeWhenReleased(GLib.DateTime.new_now_local().format(format));
        });
    }

    disable() {
        global.display.disconnect(this._signalId);
        for (const action of this._actions.keys()) {
            Main.wm.allowKeybinding(
                Meta.external_binding_name_for_action(action), Shell.ActionMode.NONE);
            global.display.ungrab_accelerator(action);
        }
        if (this._timeoutId)
            GLib.source_remove(this._timeoutId);
        this._timeoutId = 0;
        this._actions = null;
        this._keyboard = null;
    }

    _typeWhenReleased(text) {
        if (this._timeoutId)
            GLib.source_remove(this._timeoutId);
        let waited = 0;
        this._timeoutId = GLib.timeout_add(GLib.PRIORITY_DEFAULT, POLL_MS, () => {
            const [, , mods] = global.get_pointer();
            if (mods & HELD_MASK) {
                waited += POLL_MS;
                if (waited < MAX_WAIT_MS)
                    return GLib.SOURCE_CONTINUE;
                // Still held: give up rather than sending Super+digits
                this._timeoutId = 0;
                return GLib.SOURCE_REMOVE;
            }
            this._type(text);
            this._timeoutId = 0;
            return GLib.SOURCE_REMOVE;
        });
    }

    _type(text) {
        // notify_keyval maps the keysym to the current layout (adds Shift if needed)
        let time = GLib.get_monotonic_time();
        for (const char of text) {
            const keyval = Clutter.unicode_to_keysym(char.codePointAt(0));
            this._keyboard.notify_keyval(time++, keyval, Clutter.KeyState.PRESSED);
            this._keyboard.notify_keyval(time++, keyval, Clutter.KeyState.RELEASED);
        }
    }
}
