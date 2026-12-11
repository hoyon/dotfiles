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

-- Workspaces are hym's (~/hym). cmd+; opens its cockpit; cmd+, acts on the one
-- this session belongs to (hym works that out from the session). Each opens
-- floating over the focused pane and closes itself once done. Going through
-- fish puts ~/.cargo/bin, where hym lives, on PATH.
local LARGE = { 0.08, 0.06, 0.84, 0.88 }
local HYM = os.getenv("HOME") .. "/.cargo/bin/hym"

local function run_hym(args, timeout)
  local session = rex.session.view({})
  local command = { HYM }
  for _, arg in ipairs(args) do
    command[#command + 1] = arg
  end
  return rex.exec(command, {
    timeout = timeout,
    cwd = block_directory(focused_block_id()),
    env ={ HOME = os.getenv("HOME"), PATH = exec_path, REX_SESSION = session and session.session_id },
  })
end

-- The hym workspace this session or the focused pane's directory belongs to,
-- or nil outside one or where hym isn't installed.
local function current_workspace()
  local result = run_hym({ "ws", "show", "--json" }, 2)
  if result and result.ok then
    local ok, workspace = pcall(rex.json.decode, result.stdout)
    if ok and type(workspace) == "table" and workspace.root then
      return workspace
    end
  end
end

-- Emacs opens the workspace as a tab group named after it, or with no
-- workspace, the focused pane's directory. emacsclient's -a '' starts an
-- Emacs daemon when none is running.
--
-- The pane starts at 80x24 and only gets its real size once the window is
-- selected below. Emacs drops a resize that lands while it's still setting
-- up the frame's tty, leaving the frame at 80x24 for good, so emacsclient
-- waits for the real size first, giving up after 2s.
local AWAIT_PANE_SIZE = 'i=0; while [ "$(stty size)" = "24 80" ] && [ $i -lt 40 ]; do sleep 0.05; i=$((i + 1)); done; exec "$@"'

rex.action({
  name = "new_emacs_tab",
  title = "New Emacs Tab",
  description = "Open a tab with Emacs on this session's workspace or the focused pane's directory.",
  category = "Tab",
  run = function()
    local view = rex.session.view({})
    local directory = block_directory(focused_block_id()) or os.getenv("HOME")
    local workspace = current_workspace()
    local elisp
    if workspace then
      directory = workspace.root
      elisp = string.format("(hym/open-project-tab %q %q)", directory, workspace.name or workspace.slug)
    else
      elisp = string.format("(hym/open-project-tab %q nil)", directory)
    end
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
            command = { "/bin/sh", "-c", AWAIT_PANE_SIZE, "sh", "emacsclient", "-t", "-a", "", "--eval", elisp },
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

-- Ask hym how big a view's first screen is, so its pane opens at that size
-- rather than flashing up at another and being resized.
local function sized_for(view, fallback)
  return function()
    local result = run_hym({ "ui", view, "--bounds" }, 2)
    local bounds = {}
    if result and result.ok then
      for n in result.stdout:gmatch("[%d.]+") do
        bounds[#bounds + 1] = tonumber(n)
      end
    end
    return #bounds == 4 and bounds or fallback
  end
end

local function float(label, command, bounds)
  rex.session.new_layer({
    bounds = bounds,
    focus = true,
    layout = {
      block = {
        flavor = terminal .. ".shell",
        label = label,
        options = {
          shell = find_program("fish"),
          command = command,
          cwd = block_directory(focused_block_id()),
        },
      },
    },
  })
end

local function ui(view)
  return { "hym", "ui", view }
end

-- The floating layers in this session holding a block labelled LABEL, and
-- whether one of them is in the window showing.
local function floats_labelled(label)
  local view = rex.session.view({})
  local layers, here = {}, false
  for _, window in ipairs(view and view.windows or {}) do
    for _, layer in ipairs(window.layers or {}) do
      for _, block in ipairs(layer.blocks or {}) do
        if layer.kind ~= "tiled" and block.label == label then
          layers[#layers + 1] = layer.layer_id
          here = here or window.window_id == view.active_window_id
        end
      end
    end
  end
  return layers, here
end

-- Once an action run from the palette is done, the app puts focus back on
-- the pane the palette was opened from, taking it off any float the action
-- opened. Neither delaying within the action nor queueing a client action
-- gets in after that, so the float's pane takes focus back itself.
local function refocusing(ctx, command)
  if ctx.origin ~= "palette" then
    return command
  end
  local wrapped = { "/bin/sh", "-c", '(sleep 0.3; rex focus "$REX_BLOCK") >/dev/null 2>&1 & exec "$@"', "sh" }
  for _, arg in ipairs(command) do
    wrapped[#wrapped + 1] = arg
  end
  return wrapped
end

-- An action that floats COMMAND, or closes it when it's showing. hym keeps
-- the place each view was left in, so closing it under the UI loses
-- nothing.
local function toggle_action(name, title, description, category, command, bounds)
  local action = "hym_" .. name
  rex.action({
    name = action,
    title = title,
    description = description,
    category = category,
    run = function(ctx)
      local layers, here = floats_labelled(name)
      for _, layer_id in ipairs(layers) do
        rex.session.close_layer({ layer_id = layer_id })
      end
      if not here then
        float(name, refocusing(ctx, command), type(bounds) == "function" and bounds() or bounds)
      end
    end,
  })
  return action
end

local toggles = {
  [toggle_action("cockpit", "Cockpit", "Every workspace, and the pull requests waiting on you.", "Workspaces", { "hym", "ui" }, LARGE)] = "cmd+;",
  [toggle_action("overview", "Overview", "Where this workspace stands: branches, changes and pull requests.", "This workspace", ui("overview"), LARGE)] = "cmd+o",
}
for action, key in pairs(toggles) do
  rex.bind(key, action)
end

-- Rex has no notifications, so a message is a pick with nothing to pick.
local function tell(title, message)
  rex.ui.pick({ title = title, items = { { id = "ok", title = message } } })
end

-- Take hym's quick action ENTRY through its questions in the palette. hym
-- decides each next question from the answers so far, and acts once it has
-- what it needs.
local function stepped(entry)
  return function()
    local answers = {}
    while true do
      local args = { "step", entry.id }
      for _, answer in ipairs(answers) do
        args[#args + 1] = answer
      end
      local result = run_hym(args, 120)
      if not (result and result.ok) then
        return tell(entry.title, "hym failed: " .. tostring(result and result.stderr))
      end
      local step = rex.json.decode(result.stdout)
      local answer, why, detail
      if step.step == "pick" then
        answer, why, detail = rex.ui.pick({ title = step.title, placeholder = step.placeholder, items = step.items })
      elseif step.step == "input" then
        answer, why, detail = rex.ui.input({ title = step.title, placeholder = step.placeholder })
      elseif step.step == "failed" then
        return tell(entry.title, step.message)
      else
        return
      end
      if not answer then
        if why ~= "cancelled" then
          rex.log("warn", "hym " .. entry.id .. ": " .. tostring(why) .. " " .. tostring(detail))
        end
        return
      end
      answers[#answers + 1] = step.answer .. "=" .. answer
    end
  end
end

-- hym's quick actions on this session's workspace, each a key after cmd+,
-- so that pausing there brings up Rex's hints for them. One that's already
-- a toggle above keeps its toggle.
local QUICK = "cmd+,"
local listed = rex.exec({ HYM, "actions", "--json" }, {
  timeout = 2,
  env = { HOME = os.getenv("HOME"), PATH = exec_path },
})
if listed and listed.ok then
  for _, entry in ipairs(rex.json.decode(listed.stdout)) do
    local action = "hym_" .. (entry.id:gsub("-", "_"))
    if not toggles[action] then
      rex.action({
        name = action,
        title = entry.title,
        description = entry.description,
        category = "This workspace",
        run = entry.in_palette and stepped(entry) or function(ctx)
          float(entry.id, refocusing(ctx, ui(entry.id)), sized_for(entry.id, LARGE)())
        end,
      })
    end
    rex.bind(QUICK .. ">" .. entry.key, action)
  end
else
  rex.log("warn", "hym actions failed, so " .. QUICK .. " has no quick actions: " .. tostring(listed and listed.stderr))
end

-- The sidebar is read alongside the agent rather than over it, so it's
-- tiled down the right of the whole tab instead of floating. It follows
-- what the agent in the focused pane posts.
local SIDEBAR = "hym_sidebar"
local SIDEBAR_SHARE = 0.36

rex.action({
  name = SIDEBAR,
  title = "Sidebar",
  description = "What this workspace's agents have posted for you, beside them.",
  category = "This workspace",
  run = function()
    local view = rex.session.view({})
    for _, window in ipairs(view and view.windows or {}) do
      if window.window_id == view.active_window_id then
        for _, layer in ipairs(window.layers or {}) do
          if layer.kind == "tiled" then
            for _, block in ipairs(layer.blocks or {}) do
              if block.label == SIDEBAR then
                rex.call("block.close", { session_id = view.session_id, block_id = block.block_id })
                return
              end
            end
            local layout = layer.layout or {}
            local root = (layout.split and layout.split.split_id) or layout.block_id
            local beside = window.focused_block_id
            rex.session.new_split({
              session_id = view.session_id,
              anchor_id = root,
              direction = "horizontal",
              side = "after",
              ratio = 1 - SIDEBAR_SHARE,
              focus = true,
              layout = {
                block = {
                  flavor = terminal .. ".shell",
                  label = SIDEBAR,
                  options = {
                    shell = find_program("fish"),
                    command = { "hym", "ui", "sidebar", "--beside", beside },
                    cwd = block_directory(beside),
                  },
                },
              },
            })
            return
          end
        end
      end
    end
  end,
})
rex.bind("cmd+i", SIDEBAR)

require("cheatsheet")
rex.bind("cmd+/", "cheat_sheet")
