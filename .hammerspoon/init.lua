-- Command-line access (the `hs` binary), used to measure and test the
-- window layout below.
require("hs.ipc")

--- Window layout constants (see organizeWindows() below)
-- Visible size, in points, of a fresh 80x24 Alacritty window, per machine
-- (keyed by hs.host.localizedName()).  The size depends on the font size of
-- each machine's untracked Alacritty local-override.toml: measure it again
-- with the `hs` CLI on each machine, and after any font size change.
local layoutDefaultSizeByHost = {
  ["beast"] = { width = 608, height = 408 },
}
local layoutHostName = hs.host.localizedName()
local layoutHostSize = layoutDefaultSizeByHost[layoutHostName] or {}
layoutConstants = {
  hostName = layoutHostName,
  defaultWidth = layoutHostSize.width,   -- nil when the host is not measured
  defaultHeight = layoutHostSize.height, -- nil when the host is not measured
  gap = 20,       -- around the work area and between adjacent panes
  planMin = 200,  -- minimum height of the flexing panes (PLAN, START)
  minSize = 100,  -- minimum width / height of any pane
}

function whenWorking(thenDo, otherwiseDo)
  return function()
    output, status = hs.execute('ps aux | grep ssh.*sock5 | grep -v grep')
    if status ~= nil then
      thenDo()
    else
      otherwiseDo()
    end
  end
end

--- Quick open applications
local hyper = {"ctrl", "cmd", "alt", "shift"}

function switchTo(name, windowTitle)
  return function()
    if windowTitle then
      -- Every window of the application whose title contains windowTitle,
      -- frontmost first.  Each Alacritty window runs as its own process, so
      -- match on the application name rather than one application's windows.
      local matches = {}
      for _, win in ipairs(hs.window.orderedWindows()) do
        local app = win:application()
        if app and app:name() == name and win:title():find(windowTitle, 1, true) then
          table.insert(matches, win)
        end
      end
      if #matches == 0 then
        hs.alert.show("Launching apps by title not supported...")
        return
      end
      local focusedWindow = hs.window.focusedWindow()
      if focusedWindow and focusedWindow:id() == matches[1]:id() then
        -- Already focused... cycle the group: raise the backmost match, so
        -- repeated presses visit every match (like AHK's GroupActivate).
        matches[#matches]:focus()
      else
        matches[1]:focus()
      end
    else
      local frontmost = hs.application.frontmostApplication()
      if name == frontmost:name() then
        -- Already focused... cycle the group
        -- I had to enable Hammerspoon under System Preferences > Security
        -- & Privacy > Privacy > Accessibility
        -- https://github.com/Hammerspoon/hammerspoon/issues/1984#issuecomment-481272133
        hs.eventtap.keyStroke({"cmd"}, "`")
      else
        -- Ohterwise... launch or focus
        hs.application.launchOrFocus(name)
        -- if name == 'Finder' then
        --   hs.appfinder.appFromName(name):activate()
        -- end
      end
    end
  end
end

function launchNew(name)
    return function()
        hs.appfinder.appFromName(name):activate()
        hs.eventtap.keyStroke({"cmd"}, "n")
    end
end

-- hs.hotkey.bind(hyper, "delete", function()
--   hs.reload()
-- end)
-- hs.hotkey.bind(hyper, ";", switchTo("/usr/local/bin/gimp"))
hs.hotkey.bind(hyper, "e", switchTo("Finder"))
hs.hotkey.bind(hyper, "o", switchTo("Spotify"))
hs.hotkey.bind(hyper, "k", switchTo("Google Chrome"))
-- hs.hotkey.bind(hyper, "k", switchTo("Brave Browser"))
-- hs.hotkey.bind(hyper, "k", switchTo("Firefox"))
hs.hotkey.bind(hyper, "j", switchTo("Alacritty", "EDITOR"))
hs.hotkey.bind(hyper, "t", switchTo("Alacritty", "TERMINAL"))
hs.hotkey.bind(hyper, "p", switchTo("Alacritty", "PLAN"))
hs.hotkey.bind(hyper, "l", switchTo("Alacritty", "LLM"))
hs.hotkey.bind(hyper, "r", switchTo("Alacritty", "START"))
-- -- Note: macOS Help menu (cmd+shift+/) blocks this binding by default.
-- -- To enable, disable shortcut 98: defaults write com.apple.symbolichotkeys AppleSymbolicHotKeys -dict-add 98 "<dict><key>enabled</key><false/></dict>"
-- -- Then log out/in or restart
-- hs.hotkey.bind(hyper, "/", switchTo("Alacritty", "LLM"))

--- Resize windows
hs.window.animationDuration = 0

local hyper2 = {"ctrl", "shift"}
function resize_pct(x, y, width, height)
  return function()
    local win = hs.window.focusedWindow()
    local frame = win:frame()
    local work_area = win:screen():frame()
    local dock_width = win:screen():fullFrame().w - work_area.w

    frame.x = dock_width + work_area.w * x
    frame.y = work_area.h * y
    frame.w = work_area.w * width
    frame.h = work_area.h * height
    win:setFrame(frame)
  end
end
function toggleFullscreen()
    return function()
        local win = hs.window.focusedWindow()
        win:toggleFullscreen()
    end
end

-- Left: main, half, small
hs.hotkey.bind(hyper2, "y", resize_pct(0, 0, 3/4, 1))
hs.hotkey.bind(hyper2, "h", resize_pct(0, 0, 1/2, 1))
hs.hotkey.bind(hyper2, "n", resize_pct(0, 0, 1/4, 1))
-- Right: main, half, small
hs.hotkey.bind(hyper2, "u", resize_pct(1/4, 0, 3/4, 1))
hs.hotkey.bind(hyper2, "j", resize_pct(1/2, 0, 1/2, 1))
hs.hotkey.bind(hyper2, "m", resize_pct(3/4, 0, 1/4, 1))
-- Maximize
hs.hotkey.bind(hyper2, "k", resize_pct(0, 0, 1, 1))
hs.hotkey.bind(hyper2, ",", toggleFullscreen())

--- Organize the Alacritty windows into the working layout
-- Column 1: PLAN / LLM (1st) / TERMINAL (1st); column 2: START / TERMINAL
-- (2nd); column 3: EDITOR; column 4: LLM (2nd), flush right.  Missing
-- columns collapse and the columns to their right shift left.

-- Pure function: given the work area already inset by the gap, the set of
-- panes present (keys plan, llm1, terminal1, start, terminal2, llm2,
-- editor), and the layout constants, return the rect of each pane to move.
function computeLayout(workArea, present, constants)
  local gap = constants.gap
  local planMin = constants.planMin
  local minSize = constants.minSize
  local waLeft = workArea.x
  local waTop = workArea.y
  local waWidth = workArea.w
  local waHeight = workArea.h
  local waRight = waLeft + waWidth
  local waBottom = waTop + waHeight

  -- Effective pane sizes: scale the defaults down when three default-width
  -- columns plus a usable EDITOR would not fit; when two default heights
  -- plus planMin do not fit, each pane of column 1 takes a third.
  local editorMin = math.floor(waWidth / 4)
  local paneWidth = constants.defaultWidth
  if paneWidth * 3 > waWidth - editorMin then
    paneWidth = math.floor((waWidth - editorMin) / 3)
  end
  if paneWidth < minSize then
    paneWidth = minSize
  end
  local paneHeight = constants.defaultHeight
  if paneHeight * 2 > waHeight - planMin then
    paneHeight = math.floor(waHeight / 3)
  end
  if paneHeight < minSize then
    paneHeight = minSize
  end
  -- Regions include the gap that the inset step shaves off, so the visible
  -- pane ends up exactly the default size.
  local paneWidthRegion = paneWidth + gap   -- column with a right neighbour
  local paneHeightRegion = paneHeight + gap -- pane with a pane below it

  -- Horizontal placement: x offsets accumulate over the existing columns.
  local column1Exists = present.plan or present.llm1 or present.terminal1
  local column2Exists = present.start or present.terminal2
  local x1 = waLeft
  local w1 = 0
  if column1Exists then
    w1 = math.min(paneWidthRegion, waWidth)
  end
  local x2 = x1 + w1
  local w2 = 0
  if column2Exists then
    w2 = math.min(paneWidthRegion, waWidth - w1)
  end
  local xEditor = x2 + w2
  local xLlm2 = waRight
  local wLlm2 = 0
  if present.llm2 then
    wLlm2 = math.min(paneWidth, waWidth)
    xLlm2 = waRight - wLlm2
  end
  local wEditor = math.max(xLlm2 - xEditor, 0)

  -- Column 1: bottom-anchored; missing panes let the ones above expand
  -- down.  On overflow T1/L1 shrink equally so PLAN keeps planMin.
  local hTerminal1 = 0
  local hLlm1 = 0
  if present.terminal1 then
    hTerminal1 = paneHeight
  end
  if present.llm1 then
    if present.terminal1 then
      hLlm1 = paneHeightRegion
    else
      hLlm1 = paneHeight -- bottom-most, so no bottom inset to compensate
    end
  end
  if waHeight - hTerminal1 - hLlm1 < planMin then
    local divisor = (hTerminal1 > 0 and hLlm1 > 0) and 2 or 1
    local shared = math.floor((waHeight - planMin) / divisor)
    if hTerminal1 > 0 then
      hTerminal1 = shared
    end
    if hLlm1 > 0 then
      hLlm1 = shared + gap -- compensate L1's bottom inset
    end
  end
  local yBottom = waBottom
  local yTerminal1 = yBottom - hTerminal1
  yBottom = yTerminal1
  local yLlm1 = yBottom - hLlm1
  yBottom = yLlm1
  local hPlan = yBottom - waTop

  -- Column 2: START on top, TERMINAL (2nd) at the bottom, capped so START
  -- keeps planMin.
  local hTerminal2 = 0
  if present.terminal2 then
    hTerminal2 = math.min(paneHeight, waHeight - planMin)
  end

  -- Inset a region by the gap on the right and bottom sides, unless the
  -- side coincides with the (already inset) work-area boundary.
  local function insetPane(x, y, w, h)
    if x + w < waRight then
      w = w - gap
    end
    if y + h < waBottom then
      h = h - gap
    end
    return { x = x, y = y, w = w, h = h }
  end

  local rects = {}
  if present.plan then
    rects.plan = insetPane(x1, waTop, w1, hPlan)
  end
  if present.llm1 then
    rects.llm1 = insetPane(x1, yLlm1, w1, hLlm1)
  end
  if present.terminal1 then
    rects.terminal1 = insetPane(x1, yTerminal1, w1, hTerminal1)
  end
  if present.start then
    rects.start = insetPane(x2, waTop, w2, waHeight - hTerminal2)
  end
  if present.terminal2 then
    rects.terminal2 = insetPane(x2, waBottom - hTerminal2, w2, hTerminal2)
  end
  if present.llm2 then
    rects.llm2 = insetPane(xLlm2, waTop, wLlm2, waHeight)
  end
  if present.editor and wEditor > 0 then
    rects.editor = insetPane(xEditor, waTop, wEditor, waHeight)
  end
  return rects
end

-- Pane names in move order: column 1, column 2, L2, EDITOR last so it does
-- not sit under the others mid-arrangement.
local layoutPaneOrder = {
  "plan", "llm1", "terminal1", "start", "terminal2", "llm2", "editor",
}

-- Title keywords of the window groups, matched as in switchTo().
local layoutGroupKeywords = { "PLAN", "LLM", "TERMINAL", "START", "EDITOR" }

-- Every arrangeable Alacritty window on the current Space.  Each window
-- runs as its own alacritty process, so enumerate all of them.
function alacrittyWindows()
  local windows = {}
  for _, app in ipairs(hs.application.applicationsForBundleID("org.alacritty")) do
    for _, win in ipairs(app:allWindows()) do
      if win:isStandard() and not win:isMinimized() and not win:isFullScreen() then
        table.insert(windows, win)
      end
    end
  end
  return windows
end

-- The Alacritty windows whose title contains keyword, sorted by current x
-- (leftmost first).
function alacrittyWindowsWithTitle(windows, keyword)
  local matches = {}
  for _, win in ipairs(windows) do
    if win:title():find(keyword) then
      table.insert(matches, win)
    end
  end
  table.sort(matches, function(a, b) return a:frame().x < b:frame().x end)
  return matches
end

-- The windows to arrange, keyed by pane name; missing panes are absent.
-- The leftmost TERMINAL / LLM window is the 1st instance, the next
-- leftmost the 2nd (this self-stabilizes after one arrangement).
function collectLayoutWindows()
  local windows = alacrittyWindows()
  local plans = alacrittyWindowsWithTitle(windows, "PLAN")
  local llms = alacrittyWindowsWithTitle(windows, "LLM")
  local terminals = alacrittyWindowsWithTitle(windows, "TERMINAL")
  local starts = alacrittyWindowsWithTitle(windows, "START")
  local editors = alacrittyWindowsWithTitle(windows, "EDITOR")
  return {
    plan = plans[1],
    llm1 = llms[1],
    llm2 = llms[2],
    terminal1 = terminals[1],
    terminal2 = terminals[2],
    start = starts[1],
    editor = editors[1],
  }
end

-- The screen to arrange on: the focused window's, else the main screen.
function layoutTargetScreen()
  local focusedWindow = hs.window.focusedWindow()
  if focusedWindow and focusedWindow:screen() then
    return focusedWindow:screen()
  end
  return hs.screen.mainScreen()
end

function organizeWindows()
  local constants = layoutConstants
  if not constants.defaultWidth or not constants.defaultHeight then
    hs.alert.show("Window layout: no 80x24 size measured for host '"
      .. tostring(constants.hostName) .. "'")
    return
  end
  local frame = layoutTargetScreen():frame()
  local gap = constants.gap
  local workArea = {
    x = frame.x + gap,
    y = frame.y + gap,
    w = frame.w - 2 * gap,
    h = frame.h - 2 * gap,
  }
  local panes = collectLayoutWindows()
  local present = {}
  for name, _ in pairs(panes) do
    present[name] = true
  end
  local rects = computeLayout(workArea, present, constants)
  for _, name in ipairs(layoutPaneOrder) do
    if panes[name] and rects[name] then
      panes[name]:setFrame(rects[name])
    end
  end

  -- Rescue any window that ended up too small or off the work area.
  local minSize = constants.minSize
  local waRight = workArea.x + workArea.w
  local waBottom = workArea.y + workArea.h
  local rescueWidth = math.floor(workArea.w / 2)
  local rescueRect = {
    x = workArea.x + math.floor((workArea.w - rescueWidth) / 2),
    y = workArea.y + math.floor((workArea.h - minSize) / 2),
    w = rescueWidth,
    h = minSize,
  }
  for _, name in ipairs(layoutPaneOrder) do
    local win = panes[name]
    if win and rects[name] then
      local f = win:frame()
      if f.w < minSize or f.h < minSize
          or f.x + f.w < workArea.x or f.y + f.h < workArea.y
          or f.x > waRight or f.y > waBottom then
        win:setFrame(rescueRect)
      end
    end
  end
end

-- Show the geometry the layout code sees: an alert summary, plus a full
-- dump to the Hammerspoon console.
function layoutDiagnostics()
  local function formatFrame(f)
    return string.format("x=%.0f y=%.0f w=%.0f h=%.0f", f.x, f.y, f.w, f.h)
  end
  local constants = layoutConstants
  local screen = layoutTargetScreen()
  local lines = {}
  table.insert(lines, "Host: " .. tostring(constants.hostName))
  table.insert(lines, "Screen: " .. tostring(screen:name()) .. "  frame " .. formatFrame(screen:frame()))
  local focusedWindow = hs.window.focusedWindow()
  if focusedWindow then
    table.insert(lines, "Focused window: " .. formatFrame(focusedWindow:frame()))
  else
    table.insert(lines, "Focused window: none")
  end
  table.insert(lines, string.format("Constants: %s x %s, gap %d, planMin %d, minSize %d",
    tostring(constants.defaultWidth), tostring(constants.defaultHeight),
    constants.gap, constants.planMin, constants.minSize))
  local windows = alacrittyWindows()
  for _, keyword in ipairs(layoutGroupKeywords) do
    local matches = alacrittyWindowsWithTitle(windows, keyword)
    table.insert(lines, keyword .. ": " .. #matches .. " window(s)")
    for index = 1, math.min(#matches, 3) do
      table.insert(lines, "  #" .. index .. " " .. formatFrame(matches[index]:frame()))
    end
  end
  local report = table.concat(lines, "\n")
  print("Layout diagnostics\n" .. report)
  hs.alert.show(report, 10)
end

hs.hotkey.bind(hyper, "s", organizeWindows)
hs.hotkey.bind(hyper, "d", layoutDiagnostics)

---
hs.alert.show("HS init config... reloaded")
