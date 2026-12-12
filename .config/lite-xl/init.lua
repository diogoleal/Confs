-- Lite XL user config. Linked to ~/.config/lite-xl/init.lua by `make lite-xl`.
-- Colors and font come from plugins/omarchy.lua, which follows the Omarchy theme.

local core = require "core"
local config = require "core.config"
local keymap = require "core.keymap"

-- Editing
config.indent_size = 4
config.tab_type = "soft"
config.line_limit = 100
config.scroll_past_end = true
config.highlight_current_line = true
config.line_height = 1.25
config.max_log_items = 200

-- Quiet the UI
config.transitions = false
config.animate_drag_scroll = false

-- Also hide these folders from the project tree and fuzzy finder
for _, pattern in ipairs { "^%.venv/", "^target/", "^dist/", "^build/", "^%.direnv/" } do
  table.insert(config.ignore_files, pattern)
end

-- Size. Lite XL takes its scale from GDK_SCALE, which Omarchy sets to 2 for
-- XWayland apps; Lite XL is native Wayland and Hyprland already scales it per
-- monitor, so that doubled everything. Use 1 (or LITE_SCALE) for the whole UI.
-- Ctrl+= / Ctrl+- / Ctrl+wheel still zoom, and Ctrl+0 goes back to this value.
local ui_scale = tonumber(os.getenv("LITE_SCALE")) or 1
config.plugins.scale = { mode = "ui", default_scale = ui_scale }
core.add_thread(function()
  local command = require "core.command"
  local scale = require "plugins.scale"
  command.add(nil, { ["scale:reset"] = function() scale.set(ui_scale) end })
end)

-- Dead keys (us-intl via fcitx5): the pending composition ("¨" for ") is
-- inserted as a selection, so autoinsert wrapped it in quotes and the end of the
-- composition then deleted the lot. Drop the composition text first, so
-- autoinsert sees a plain keystroke. Wraps the final handler, after plugins load.
core.add_thread(function()
  local DocView = require "core.docview"
  local on_text_input = DocView.on_text_input
  function DocView:on_text_input(text)
    if self.ime_status and self.doc:has_selection() then self.doc:text_input("") end
    self.ime_status = false
    return on_text_input(self, text)
  end
end)

-- Bundled plugins
config.plugins.trimwhitespace = { enabled = true, trim_empty_end_lines = true }
config.plugins.lineguide = { enabled = true, rulers = { config.line_limit } }
config.plugins.drawwhitespace = { enabled = false }
config.plugins.toolbarview = false
config.plugins.linewrapping = { mode = "word", guide = false }

-- Language servers (plugins/lsp, installed by `make lite-xl`; the servers come
-- from pacman). Completion, hover, go to definition, diagnostics, formatting.
local has_lsp, lspconfig = pcall(require, "plugins.lsp.config")
if has_lsp then
  lspconfig.pyright.setup { file_patterns = { "%.py$", "%.pyi$" } }
  lspconfig.bashls.setup {
    file_patterns = { "%.sh$", "%.bash$", "%.bashrc$", "%.bash_profile$", PATHSEP .. "PKGBUILD$" },
  }
  lspconfig.marksman.setup { language = "markdown", file_patterns = { "%.md$", "%.markdown$" } }
  -- lsp:view-all-diagnostics took ctrl+alt+e, which is claude:edit here.
  keymap.unbind("ctrl+alt+e", "lsp:view-all-diagnostics")
  keymap.add { ["ctrl+alt+shift+e"] = "lsp:view-all-diagnostics" }
end

-- Extra keys (Lite XL has no chords, so no Sublime-style ctrl+k sequences).
-- ctrl+shift+p, ctrl+p, ctrl+d, ctrl+shift+d, ctrl+shift+k already match Sublime.
-- Full table: README.md next to this file.
keymap.add {
  ["ctrl+b"] = "treeview:toggle",
  ["alt+z"]  = "line-wrapping:toggle",
}

core.log_quiet("Loaded init.lua")
