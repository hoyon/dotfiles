-- Rex key binding cheat sheet
--
-- Shows every binding in your config, read live from the keymap, in a
-- popup floating over the window. Bindings are grouped by category in
-- columns and paged with less.
--
-- Install: save as ~/.config/rex/cheatsheet.lua, then in init.lua:
--
--   require("cheatsheet")
--   rex.bind("cmd+/", "cheat_sheet")

local TERMINAL = "com.superlogical.terminal"
local SHELL = "com.superlogical.terminal.shell"

local function write_temp(text)
  local path = os.tmpname()
  local f = assert(io.open(path, "w"))
  f:write(text)
  f:close()
  return path
end

-- The largest share of the window the popup takes before less scrolls it.
local POPUP_MAX = 0.92

local function popup(command, bounds)
  local _, err = rex.session.new_layer({
    bounds = bounds,
    focus = true,
    layout = rex.layout.block({ flavor = SHELL, options = { command = command } }),
  })
  if err ~= nil then
    error(err, 0)
  end
end

local SHIFTED = {
  ["1"] = "!",
  ["2"] = "@",
  ["3"] = "#",
  ["4"] = "$",
  ["5"] = "%",
  ["6"] = "^",
  ["7"] = "&",
  ["8"] = "*",
  ["9"] = "(",
  ["0"] = ")",
  ["-"] = "_",
  ["="] = "+",
  ["["] = "{",
  ["]"] = "}",
  ["\\"] = "|",
  [";"] = ":",
  ["'"] = '"',
  [","] = "<",
  ["."] = ">",
  ["/"] = "?",
  ["`"] = "~",
}

local MOD_SYMBOLS = { { "ctrl+", "⌃" }, { "alt+", "⌥" }, { "shift+", "⇧" }, { "cmd+", "⌘" } }

local function pretty_mods(mods)
  local symbols = {}
  for _, mod in ipairs(MOD_SYMBOLS) do
    if mods:find(mod[1], 1, true) then
      symbols[#symbols + 1] = mod[2]
    end
  end
  return table.concat(symbols)
end

local function pretty_key(key)
  local mods, base = key:match("^(.-)([^+]+)$")
  if mods:find("shift+", 1, true) then
    local up = SHIFTED[base] or (base:match("^%l$") and base:upper())
    if up then
      mods, base = mods:gsub("shift%+", ""), up
    end
  end
  return pretty_mods(mods) .. base
end

local function ulen(text)
  return select(2, text:gsub("[^\128-\191]", ""))
end

local function source_order(b)
  local file, line = (b.source or ""):match("^(.-):(%d+)$")
  return (file or "~") .. string.format("%06d", tonumber(line or 0)) .. table.concat(b.keys, " ")
end

local function window_size(ctx)
  local size = rex.block.call(TERMINAL, "size", { block_id = ctx.block_id }) or {}
  local columns, rows = size.columns or 80, size.rows or 24
  local function find(node)
    if node == nil then
      return nil
    elseif node.block_id == ctx.block_id then
      return node.rect
    elseif node.split ~= nil then
      return find(node.split.before) or find(node.split.after)
    end
  end
  local view = rex.session.view({})
  for _, window in ipairs((view and view.windows) or {}) do
    for _, layer in ipairs(window.layers or {}) do
      local rect = find(layer.layout)
      if rect ~= nil then
        if window.zoomed_block_id == ctx.block_id then
          return columns, rows
        end
        return math.floor(columns / (rect[3] > 0 and rect[3] or 1)),
          math.floor(rows / (rect[4] > 0 and rect[4] or 1))
      end
    end
  end
  return columns, rows
end

local function action_info(ctx, km)
  local titles, cats = {}, {}
  local function learn(actions)
    for _, a in ipairs(actions or {}) do
      titles[a.name], cats[a.name] = a.title, a.category
    end
  end
  local ids = { ctx.client_id }
  local list = rex.call("client.list", {})
  for _, c in ipairs((list and list.clients) or {}) do
    ids[#ids + 1] = c.client_id
  end
  for _, id in ipairs(ids) do
    local client = rex.call("client.inspect", { client_id = id })
    if client ~= nil and client.actions ~= nil and #client.actions > 0 then
      learn(client.actions)
      break
    end
  end
  learn(km.actions)
  return titles, cats
end

local function config_bindings(ctx)
  local km, err = rex.call("client.keymap", {})
  if km == nil then
    error(err, 0)
  end
  local titles, cats = action_info(ctx, km)

  local bindings = {}
  for _, b in ipairs(km.bindings or {}) do
    if b.source ~= nil then
      bindings[#bindings + 1] = b
    end
  end
  table.sort(bindings, function(a, b)
    return source_order(a) < source_order(b)
  end)
  return bindings, titles, cats
end

local function args_text(args)
  local names = {}
  for name in pairs(args or {}) do
    names[#names + 1] = name
  end
  table.sort(names)
  local parts = {}
  for _, name in ipairs(names) do
    local value = args[name]
    if value == true then
      parts[#parts + 1] = "(" .. name .. ")"
    elseif value ~= false then
      parts[#parts + 1] = tostring(value)
    end
  end
  return table.concat(parts, " ")
end

local function describe(b, titles)
  if b.action == "client.key.forward" then
    return "Lua function (" .. b.source .. ")"
  end
  local title, args = titles[b.action] or b.action, args_text(b.args)
  return args == "" and title or (title .. " " .. args)
end

local function binding_groups(ctx)
  local bindings, titles, cats = config_bindings(ctx)

  local function group_name(b)
    return (b.action ~= "client.key.forward" and cats[b.action]) or "Other"
  end
  local function pretty_keys(b)
    local keys = {}
    for i, k in ipairs(b.keys) do
      keys[i] = pretty_key(k)
    end
    return table.concat(keys, " ")
  end

  -- A mode's keys are listed as sequences after the key that enters it,
  -- which then needs no line of its own.
  local entered_by, has_bindings = {}, {}
  for _, b in ipairs(bindings) do
    if b.action == "client.mode.enter" and b.args and b.args.name then
      entered_by[b.args.name] = entered_by[b.args.name] or b
    elseif b.mode then
      has_bindings[b.mode] = true
    end
  end

  local groups, by_name = {}, {}
  for _, b in ipairs(bindings) do
    local entry = b.mode and entered_by[b.mode]
    local name, key
    if entry then
      name, key = group_name(entry), pretty_keys(entry) .. " " .. pretty_keys(b)
    elseif b.mode then
      name, key = b.mode .. " mode", pretty_keys(b)
    else
      name, key = group_name(b), pretty_keys(b)
    end
    local folded = b.action == "client.mode.enter" and b.args and has_bindings[b.args.name]
    if not folded then
      if by_name[name] == nil then
        by_name[name] = { name = name, entries = {} }
        groups[#groups + 1] = by_name[name]
      end
      table.insert(by_name[name].entries, { key = key, desc = describe(b, titles) })
    end
  end
  return groups
end

local function cheat_sheet_lines(ctx, max_columns)
  local groups = binding_groups(ctx)
  local keyw, descw, total = 0, 0, 0
  for _, g in ipairs(groups) do
    total = total + #g.entries + 2
    for _, e in ipairs(g.entries) do
      keyw, descw = math.max(keyw, ulen(e.key)), math.max(descw, ulen(e.desc))
    end
  end
  local colw = keyw + descw + 6
  local ncols = math.max(1, math.floor(max_columns / colw))
  local target = math.ceil(total / ncols)

  local columns, col = {}, {}
  for _, g in ipairs(groups) do
    if #col > 0 and #col + #g.entries + 1 > target and #columns < ncols - 1 then
      columns[#columns + 1] = col
      col = {}
    end
    if #col > 0 then
      col[#col + 1] = { text = "", len = 0 }
    end
    col[#col + 1] = { text = "\27[1m" .. g.name .. "\27[0m", len = ulen(g.name) }
    for _, e in ipairs(g.entries) do
      local text = "  " .. e.key .. string.rep(" ", keyw - ulen(e.key) + 2) .. e.desc
      col[#col + 1] = { text = text, len = ulen(text) }
    end
  end
  columns[#columns + 1] = col

  local lines, rows = {}, 0
  for _, c in ipairs(columns) do
    rows = math.max(rows, #c)
  end
  for r = 1, rows do
    local parts = {}
    for i, c in ipairs(columns) do
      local cell = c[r] or { text = "", len = 0 }
      parts[i] = cell.text .. (i < #columns and string.rep(" ", colw - cell.len) or "")
    end
    lines[r] = (table.concat(parts):gsub("%s+$", ""))
  end
  return lines
end

rex.action({
  name = "cheat_sheet",
  title = "Key Binding Cheat Sheet",
  category = "Workflows",
  run = function(ctx)
    local columns, rows = window_size(ctx)
    -- Two cells of border plus a one-cell margin across; across the rows, the
    -- border and pane header take three and less's prompt one more.
    local lines = cheat_sheet_lines(ctx, math.floor(columns * POPUP_MAX) - 4)
    local width = 0
    for i, line in ipairs(lines) do
      lines[i] = " " .. line
      width = math.max(width, ulen((lines[i]:gsub("\27%[[%d;]*m", ""))))
    end
    local w = math.min(POPUP_MAX, (width + 3) / columns)
    local h = math.min(POPUP_MAX, (#lines + 4) / rows)
    local path = write_temp(table.concat(lines, "\n") .. "\n")
    popup(
      { "sh", "-c", 'less -RS~ -P "q to close" "$1"; rm -f "$1"', "sh", path },
      { (1 - w) / 2, (1 - h) / 2, w, h }
    )
  end,
})
