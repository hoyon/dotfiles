local terminal = "com.superlogical.terminal"
-- Actions run with the server's PATH, which lacks Homebrew, so programs are
-- found through a shell given a PATH that covers macOS and Linux layouts.
local exec_dirs = { "/opt/homebrew/bin", "/usr/local/bin", "/usr/bin", "/bin" }
local exec_path = table.concat(exec_dirs, ":")

local function find_program(name)
  for _, dir in ipairs(exec_dirs) do
    local path = dir .. "/" .. name
    local file = io.open(path)
    if file then
      file:close()
      return path
    end
  end
end

-- Evaluate ELISP in the running Emacs and return the printed result, or nil
-- when Emacs can't be reached or the evaluation fails.
local function emacs_eval(elisp)
  local result = rex.exec(
    { "/bin/sh", "-c", 'exec emacsclient -e "$1"', "sh", elisp },
    { timeout = 1, env = { PATH = exec_path } }
  )
  if result and result.ok then
    return (result.stdout:gsub("\n$", ""))
  end
end

-- ctx.block_id names the caller's own pane when an action runs from the CLI,
-- while focus_direction always works from the focused pane, so resolve that.
local function focused_block_id()
  local view = rex.session.view({})
  for _, window in ipairs(view and view.windows or {}) do
    if window.window_id == view.active_window_id then
      return window.focused_block_id
    end
  end
end

-- Emacs gets the first go at the keys so they walk its windows before
-- leaving the pane; see hym/rex-windmove in ~/.emacs.d/rex.el.
local function moved_within_emacs(block_id, direction)
  local process = rex.block.call(terminal, "process", { block_id = block_id })
  local foreground = process and process.foreground
  if not (foreground and foreground.name == "emacsclient") then
    return false
  end
  return emacs_eval(string.format("(hym/rex-windmove '%s %q)", direction, block_id)) == "t"
end

-- The shell reports its directory as a file:// URL, host included.
local function block_directory(block_id)
  local result = rex.block.call(terminal, "pwd", { block_id = block_id })
  local path = result and result.pwd and result.pwd:match("^file://[^/]*(/.*)$")
  return path and (path:gsub("%%(%x%x)", function(hex)
    return string.char(tonumber(hex, 16))
  end))
end

-- hym/workspace-rex-show in ~/.emacs.d/workspaces-rex.el opens the workspace
-- that owns this session, falling back to the directory.
rex.action({
  name = "new_emacs_tab",
  title = "New Emacs Tab",
  description = "Open a tab with Emacs on this session's workspace or the focused pane's directory.",
  category = "Tab",
  run = function()
    local view = rex.session.view({})
    local directory = block_directory(focused_block_id())
    local elisp = string.format("(hym/workspace-rex-show %q nil %q)",
      view and view.session_id or "", directory or "~/")
    local created = rex.session.new_window({
      window_label = "emacs",
      layout = {
        block = {
          flavor = terminal .. ".shell",
          label = "emacs",
          -- Run through fish, whose job control gives emacsclient its own
          -- foreground process group; without one, Rex sees the pane's
          -- program as login and neither shows Emacs nor routes cmd+hjkl to it.
          options = {
            shell = find_program("fish"),
            command = { "emacsclient", "-t", "--eval", elisp },
            cwd = directory,
          },
        },
      },
    })
    -- The new window becomes the session's active one, but the app keeps
    -- showing whichever tab it had selected until told otherwise. Asked
    -- straight away, it hasn't heard of the window yet and ignores the
    -- request; rex.sleep is unavailable in config actions, hence the exec.
    if created then
      rex.exec({ "/bin/sleep", "0.1" })
      rex.client.queue("session.select", {
        session_id = view.session_id,
        window_id = created.window_id,
      })
    end
  end,
})
rex.bind("cmd+e", "new_emacs_tab")

for key, direction in pairs({ h = "left", j = "down", k = "up", l = "right" }) do
  rex.action({
    name = "navigate_" .. direction,
    title = "Navigate " .. direction,
    description = "Move to the Emacs window or pane " .. direction .. " of this one.",
    category = "Pane",
    repeats = true,
    run = function()
      local block_id = focused_block_id()
      if not (block_id and moved_within_emacs(block_id, direction)) then
        rex.session.focus_direction({ direction = direction })
      end
    end,
  })
  rex.bind("cmd+" .. key, "navigate_" .. direction)
end

-- cmd+; then a letter opens a program from apps.sh floating over the focused
-- pane, in that pane's directory.
local apps = {
  d = { name = "diff", title = "Diff (delta)" },
  t = { name = "difft", title = "Diff (difftastic)" },
  p = { name = "prs", title = "Pull Requests" },
  m = { name = "markdown", title = "Markdown" },
  f = { name = "files", title = "Files" },
}

for key, app in pairs(apps) do
  local action = "app_" .. app.name
  rex.action({
    name = action,
    title = app.title,
    description = "Open " .. app.title .. " floating over the focused pane.",
    category = "Apps",
    run = function()
      rex.session.new_layer({
        bounds = { 0.04, 0.04, 0.92, 0.92 },
        focus = true,
        layout = {
          block = {
            flavor = terminal .. ".shell",
            label = app.name,
            options = {
              shell = find_program("fish"),
              command = { "bash", os.getenv("HOME") .. "/.config/rex/apps.sh", app.name },
              cwd = block_directory(focused_block_id()),
            },
          },
        },
      })
    end,
  })
  rex.bind("apps/" .. key, action)
end
rex.bind("cmd+;", "client.mode.enter", { name = "apps", once = true })

require("cheatsheet")
rex.bind("cmd+/", "cheat_sheet")
