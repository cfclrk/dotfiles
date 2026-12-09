-- rex config

-- Copy mode: Emacs-style keys
-- ---------------------------
--
-- `copy/` bindings apply only while in copy mode (shift+cmd+c), so these don't
-- affect the shell. The built-in vi keys (h/j/k/l, v, y, /, etc.) still work,
-- except where an Emacs key below replaces a default (ctrl+f/b/e/v).
--
-- The alt+ keys need Option to send Alt: Settings > Terminal > Keyboard >
-- Option key.

local function move(key, to)
  rex.bind("copy/" .. key, "pane.copy_mode.move", { to = to })
end

-- Characters and lines
move("ctrl+f", "right")
move("ctrl+b", "left")
move("ctrl+n", "down")
move("ctrl+p", "up")

-- Words
move("alt+f", "word_end")
move("alt+b", "word_backward")

-- Beginning / end of line
move("ctrl+a", "line_start")
move("ctrl+e", "line_end")
move("alt+m", "line_first_non_blank")

-- Pages
move("ctrl+v", "page_down")
move("alt+v", "page_up")

-- Paragraphs: M-{ and M-}
move("alt+shift+[", "paragraph_backward")
move("alt+shift+]", "paragraph_forward")

-- Top / bottom of scrollback: M-< and M->
move("alt+shift+,", "history_top")
move("alt+shift+.", "history_bottom")

-- Select (set mark), cancel
rex.bind("copy/ctrl+space", "pane.copy_mode.select", { mode = "char" })
rex.bind("copy/ctrl+g", "pane.copy_mode.exit")

-- Search
rex.bind("copy/ctrl+s", "pane.copy_mode.search", { direction = "forward" })
rex.bind("copy/ctrl+r", "pane.copy_mode.search", { direction = "backward" })
