/* Document-level listeners for the table column menu. See MenuListener
 * for the shared machinery.
 *
 * Keys are handled at the document level (rather than via
 * tabindex+on_keydown on the menu div) so the menu never has to take
 * focus from the editor. */

include MenuListener.Make(
          MenuListener.App,
          {
            /* Not `context-menu`, which the editor's menu also has: this class is
             * how the listener tells that a column menu is still on the page. */
            let menu_class = "column-menu";
            let supports_keys = true;
            let scroll_into_view = true;
            let close_on_scroll = false;
            let close_on_other_keys = true;
          },
        );
