-- mod-version:3
-- Claude Code from the command palette, through `claude -p` (your Claude Code
-- login, no API key).
--
--   ctrl+alt+a  claude:ask      question about the selection, or the whole file
--   ctrl+alt+x  claude:explain  explain the selection or file
--   ctrl+alt+v  claude:review   look for bugs in the selection or file
--   ctrl+alt+e  claude:edit     rewrite the selection (or file) following an instruction
--   ctrl+alt+c  claude:cancel   stop the running request
--
-- ask/explain/review answer in a "Claude" panel on the right and may read
-- other project files (Read, Grep, Glob only). edit gets no tools and replaces
-- the text in place, so ctrl+z undoes it.

local core = require "core"
local common = require "core.common"
local config = require "core.config"
local command = require "core.command"
local keymap = require "core.keymap"
local style = require "core.style"
local syntax = require "core.syntax"
local DocView = require "core.docview"

config.plugins.claude = common.merge({
  command = "claude",
  model = nil,                     -- e.g. "sonnet"; nil uses Claude Code's default
  read_tools = "Read,Grep,Glob",   -- tools for ask/explain/review
  timeout = 300,                   -- seconds
}, config.plugins.claude)

local running -- { proc = process, label = string }

local function status(text, color)
  core.status_view:show_message("i", color or style.text, text)
end

-- Text the request is about: the selection, else the whole file.
local function target(doc)
  local l1, c1, l2, c2 = doc:get_selection(true)
  local selected = l1 ~= l2 or c1 ~= c2
  if not selected then
    l1, c1 = 1, 1
    l2 = #doc.lines
    c2 = #doc.lines[l2]
  end
  return {
    doc = doc,
    text = doc:get_text(l1, c1, l2, c2),
    selected = selected,
    range = { l1, c1, l2, c2 },
    change_id = doc:get_change_id(),
  }
end

local function describe(t)
  local name = t.doc.abs_filename or t.doc:get_name()
  if t.selected then
    return string.format("File: %s, lines %d-%d (selection).", name, t.range[1], t.range[3])
  end
  return string.format("File: %s (whole file).", name)
end

-- Result panel: one doc reused for every answer, shown in a split on the right.
local ClaudeView = DocView:extend()
function ClaudeView:get_name() return "Claude" end

local panel

local function show_answer(title, text)
  if not panel or not core.root_view.root_node:get_node_for_view(panel) then
    local doc = core.open_doc()
    doc.syntax = syntax.get("answer.md")
    -- A scratch doc: closing it should not ask to save the answer.
    doc.new_file = false
    doc.is_dirty = function() return false end
    panel = ClaudeView(doc)
    local node = core.root_view:get_active_node_default()
    node:split("right", panel)
  end
  local doc = panel.doc
  doc:remove(1, 1, #doc.lines, #doc.lines[#doc.lines])
  doc:insert(1, 1, "# " .. title .. "\n\n" .. text)
  doc:clean()
  doc:set_selection(1, 1)
  core.set_active_view(panel)
end

-- Runs `claude -p prompt` with stdin as context; calls on_done(output).
local function run(label, prompt, input, tools, on_done)
  if running then
    core.error("Claude is still answering (%s); claude:cancel stops it", running.label)
    return
  end
  local cmd = {
    config.plugins.claude.command, "-p", prompt,
    "--tools", tools,
    "--output-format", "text",
    "--no-session-persistence",
  }
  if config.plugins.claude.model then
    table.insert(cmd, "--model")
    table.insert(cmd, config.plugins.claude.model)
  end
  local ok, proc = pcall(process.start, cmd, { cwd = core.project_dir })
  if not ok then
    core.error("Could not start %s: %s", config.plugins.claude.command, proc)
    return
  end
  local job = { proc = proc, label = label }
  running = job

  local work = function()
    -- Feed the context, a chunk at a time if the pipe is full.
    local pos = 1
    while pos <= #input do
      local n = proc:write(input:sub(pos, pos + 65535))
      if not n then break end
      pos = pos + n
      if n == 0 then coroutine.yield(0.01) end
    end
    proc:close_stream(process.STREAM_STDIN)

    local out, err = {}, {}
    local started = system.get_time()
    local frames, frame = { "|", "/", "-", "\\" }, 0
    local function drain()
      for _, pair in ipairs { { proc.read_stdout, out }, { proc.read_stderr, err } } do
        repeat
          local chunk = pair[1](proc)
          if chunk and #chunk > 0 then pair[2][#pair[2] + 1] = chunk end
        until not chunk or #chunk == 0
      end
    end
    while true do
      local alive = proc:running()
      drain()
      if not alive then break end
      if running ~= job then return end -- cancelled
      if system.get_time() - started > config.plugins.claude.timeout then
        proc:kill()
        running = nil
        core.error("Claude: %s timed out", label)
        return
      end
      frame = frame % #frames + 1
      status(string.format("Claude: %s %s %ds", label, frames[frame],
        math.floor(system.get_time() - started)), style.accent)
      coroutine.yield(0.1)
    end
    running = nil

    local code = proc:returncode()
    local text = table.concat(out)
    if code ~= 0 or text == "" then
      local msg = table.concat(err):gsub("%s+$", "")
      core.error("Claude: %s failed (exit %s) %s", label, tostring(code),
        msg ~= "" and msg or text)
      return
    end
    status("Claude: " .. label .. " done", style.good)
    on_done(text)
  end

  core.add_thread(function()
    -- Never leave `running` set after an error, or every later call is refused.
    local ok, err = xpcall(work, debug.traceback)
    if not ok then
      if running == job then running = nil end
      if proc:running() then proc:kill() end
      core.error("Claude: %s crashed: %s", label, err)
    end
  end)
end

local function ask(label, question, t, title)
  local prompt = describe(t)
    .. " The code is on stdin. Answer in Markdown, concisely, in the language of"
    .. " the question.\n\n" .. question
  run(label, prompt, t.text, config.plugins.claude.read_tools, function(answer)
    show_answer(title or question, answer)
  end)
end

-- Remove a wrapping ``` fence the model may add despite the instructions.
local function unfence(text)
  local body = text:match("^%s*```[^\n]*\n(.-)\n```%s*$")
  return body or text
end

local function edit(instruction, t)
  local prompt = describe(t)
    .. " The text on stdin is that exact region. Rewrite it following the"
    .. " instruction below. Output only the replacement text: no explanation,"
    .. " no Markdown fences. Keep the indentation and style of the original.\n\n"
    .. "Instruction: " .. instruction
  run("edit", prompt, t.text, "", function(out)
    out = unfence(out)
    -- `claude -p` ends with a newline; keep it only if the original had one.
    if t.text:sub(-1) ~= "\n" then out = out:gsub("\n$", "") end
    local doc = t.doc
    if doc:get_change_id() ~= t.change_id then
      show_answer("Edit not applied (the file changed meanwhile)", "```\n" .. out .. "\n```")
      return
    end
    local l1, c1, l2, c2 = table.unpack(t.range)
    doc:remove(l1, c1, l2, c2)
    doc:insert(l1, c1, out)
    local el, ec = doc:position_offset(l1, c1, #out)
    doc:set_selection(el, ec, l1, c1)
  end)
end

local function prompt_for(label, fn)
  local t = target(core.active_view.doc)
  core.command_view:enter(label, {
    submit = function(text)
      if text:match("%S") then fn(text, t) end
    end,
  })
end

command.add("core.docview!", {
  ["claude:ask"] = function()
    prompt_for("Ask Claude", function(q, t) ask("ask", q, t) end)
  end,
  ["claude:explain"] = function(dv)
    ask("explain", "Explain what this code does and how.", target(dv.doc), "Explain")
  end,
  ["claude:review"] = function(dv)
    ask("review", "Review this code: point out bugs, edge cases and risky"
      .. " spots, most severe first, with line numbers. Skip style nits.", target(dv.doc),
      "Review")
  end,
  ["claude:edit"] = function()
    prompt_for("Claude edit", edit)
  end,
})

command.add(function() return running ~= nil end, {
  ["claude:cancel"] = function()
    running.proc:kill()
    running = nil
    status("Claude: cancelled", style.warn)
  end,
})

-- Lite XL has no key chords; ctrl+alt+letter is free in Lite XL and Omarchy.
keymap.add {
  ["ctrl+alt+a"] = "claude:ask",
  ["ctrl+alt+e"] = "claude:edit",
  ["ctrl+alt+x"] = "claude:explain",
  ["ctrl+alt+v"] = "claude:review",
  ["ctrl+alt+c"] = "claude:cancel",
}
