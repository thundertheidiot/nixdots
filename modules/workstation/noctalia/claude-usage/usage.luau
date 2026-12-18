--!nonstrict
local panelId = "thunder/claude-usage:usage-panel"
local colors = { ok = "#80C080", warn = "#E0C070", over = "#E07070" }
local rank = { ok = 0, warn = 1, over = 2 }
local providerNames = {
    anthropic = "Claude",
    ["openai-codex"] = "Codex",
    ["google-antigravity"] = "Antigravity",
    ["opencode-go"] = "OpenCode Go",
    zai = "Z.ai",
    deepseek = "DeepSeek",
    alibaba = "Alibaba",
    hyper = "Hyper",
}
local providerRank = { anthropic = 0, ["openai-codex"] = 1 }
local staleSec = 30 * 60
local retiredSec = 24 * 60 * 60
local updating = false
local startedAt = 0
local lastItems = nil

local function parseStamp(s)
    if type(s) ~= "string" then
        return nil
    end
    local y, mo, d, h, mi, sec, frac = s:match("^(%d+)-(%d+)-(%d+)T(%d+):(%d+):(%d+)(%.?%d*)Z$")
    if not y then
        return nil
    end
    y, mo, d = tonumber(y), tonumber(mo), tonumber(d)
    local yy = mo <= 2 and y - 1 or y
    local era = math.floor(yy / 400)
    local yoe = yy - era * 400
    local mp = mo + (mo > 2 and -3 or 9)
    local doy = math.floor((153 * mp + 2) / 5) + d - 1
    local days = era * 146097 + yoe * 365 + math.floor(yoe / 4) - math.floor(yoe / 100) + doy - 719468
    return days * 86400 + tonumber(h) * 3600 + tonumber(mi) * 60 + tonumber(sec) + (tonumber(frac) or 0)
end

local function span(sec)
    if sec < 60 then
        return "now"
    end
    local days = math.floor(sec / 86400)
    local hours = math.floor((sec % 86400) / 3600)
    local mins = math.floor((sec % 3600) / 60)
    if days > 0 then
        return string.format("%dd %dh", days, hours)
    end
    if hours > 0 then
        return string.format("%dh %02dm", hours, mins)
    end
    return string.format("%dm", mins)
end

local function windowLabel(sec)
    if not sec then
        return ""
    end
    if sec >= 86400 then
        return string.format("%dd", math.floor(sec / 86400 + 0.5))
    end
    if sec >= 3600 then
        return string.format("%dh", math.floor(sec / 3600 + 0.5))
    end
    return string.format("%dm", math.floor(sec / 60 + 0.5))
end

local function pct(n)
    return string.format("%d%%", math.floor(n + 0.5))
end

local function worst(a, b)
    if not a then
        return b
    end
    if not b then
        return a
    end
    return rank[a] >= rank[b] and a or b
end

local function shortAccount(account)
    return account:find("@", 1, true) and account or account:sub(-4)
end

local function normalize(items, now)
    local groups, ordered, counts = {}, {}, {}
    for _, item in ipairs(items) do
        local key = tostring(item.provider) .. "\0" .. tostring(item.account_id)
        local g = groups[key]
        if not g then
            g = {
                provider = item.provider,
                name = providerNames[item.provider] or item.provider,
                account = item.account_id,
                limits = {},
                seen = 0,
                limitSeen = 0,
                errorAt = 0,
                fresh = false,
                severity = nil,
                cap = nil,
            }
            groups[key] = g
            table.insert(ordered, g)
        end
        if not g.plan and item.plan ~= nil and item.plan ~= "default_claude_ai" then
            g.plan = item.plan
        end
        local observed = parseStamp(item.observed_at) or 0
        g.seen = math.max(g.seen, observed)
        -- albedo copies a report's error onto every row it stores
        if type(item.error) == "table" then
            g.error = item.error.detail or "failed"
            g.errorAt = math.max(g.errorAt, observed)
        end
        if item.limit_id == "" then
            continue
        end
        g.limitSeen = math.max(g.limitSeen, observed)
        local window, resets, used = item.window_seconds, parseStamp(item.resets_at), item.used_percent
        local state, elapsed, diff = "unknown", nil, nil
        if used and observed > 0 then
            state = "fresh"
            if now - observed > staleSec or (resets and resets <= now) then
                state = "old"
            end
            if resets and window and window > 0 then
                elapsed = math.max(0, math.min(100, (observed - (resets - window)) / window * 100))
                diff = used - elapsed
            end
        end
        local severity = "ok"
        if diff then
            if diff > 15 then
                severity = "over"
            elseif diff > 0 then
                severity = "warn"
            end
        end
        if item.status == "exhausted" then
            severity = "over"
        elseif item.status == "warning" and severity == "ok" then
            severity = "warn"
        end
        local pace = "no pace data"
        if diff then
            local pts = math.floor(math.abs(diff) + 0.5)
            pace = pts == 0 and "on pace"
                or string.format("%d pt%s %s", pts, pts == 1 and "" or "s", diff > 0 and "ahead of pace" or "under pace")
        end
        local windowText = item.window_label or windowLabel(window) or ""
        table.insert(g.limits, {
            id = item.limit_id,
            label = item.label,
            scope = item.scope,
            window = window,
            windowLabel = windowText:gsub(" window$", ""),
            used = used,
            elapsed = elapsed,
            severity = severity,
            state = state,
            pace = pace,
            resetsIn = resets and resets > now and span(resets - now) or nil,
            resetsAt = resets and noctalia.formatTime("%a %H:%M", resets) or nil,
        })
        if state == "fresh" then
            g.fresh = true
            g.severity = worst(g.severity, severity)
            g.cap = math.max(g.cap or 0, used)
        end
    end

    local kept, newest, severity = {}, 0, nil
    for _, g in ipairs(ordered) do
        -- a limit reported again after the failure clears the group's error
        if g.errorAt < g.limitSeen then
            g.error = nil
        end
        -- failed polls back off to an hour, so an error older than two with no live limit is an
        -- account albedo dropped: it keeps its last readings, which only go stale
        local dropped = g.error ~= nil and not g.fresh
        local retired = dropped and 2 * 60 * 60 or retiredSec
        if now - g.seen <= retired then
            table.sort(g.limits, function(a, b)
                if a.window ~= b.window then
                    return (a.window or math.huge) < (b.window or math.huge)
                end
                return tostring(a.label) < tostring(b.label)
            end)
            table.insert(kept, g)
            newest = math.max(newest, g.seen)
            severity = worst(severity, g.severity)
        end
    end
    for _, g in ipairs(kept) do
        counts[g.provider] = (counts[g.provider] or 0) + 1
    end
    for _, g in ipairs(kept) do
        if counts[g.provider] > 1 then
            g.tag = shortAccount(tostring(g.account))
        end
    end
    table.sort(kept, function(a, b)
        local ra, rb = providerRank[a.provider] or 2, providerRank[b.provider] or 2
        if ra ~= rb then
            return ra < rb
        end
        if a.provider ~= b.provider then
            return a.provider < b.provider
        end
        return tostring(a.account) < tostring(b.account)
    end)
    return {
        groups = kept,
        severity = severity,
        updated = newest > 0 and (now - newest < 60 and "just now" or span(now - newest) .. " ago") or "never",
        stale = false,
    }
end

local function groupLabel(g)
    return g.tag and (g.name .. " (" .. g.tag .. ")") or g.name
end

local function barTree(usage)
    local parts = { "updated " .. usage.updated .. " via albedo" }
    if usage.stale then
        table.insert(parts, "albedo unreachable, showing the last reading")
    end
    -- one claude account in the bar: a fresh reading beats a newer stale one
    local claude = nil
    for _, g in ipairs(usage.groups) do
        local fresh = g.cap ~= nil
        if g.provider == "anthropic"
            and (not claude or (fresh and not claude.cap) or (fresh == (claude.cap ~= nil) and g.seen > claude.seen))
        then
            claude = g
        end
    end
    local severity = claude and claude.severity or usage.severity
    if claude and not claude.severity then
        severity = nil
    end
    local items = {
        ui.glyph({
            name = "gauge",
            size = 16,
            color = colors[severity] or "on_surface/0.4",
        }),
    }
    if claude then
        if claude.error then
            table.insert(parts, groupLabel(claude) .. " " .. claude.error)
        end
        for _, l in ipairs(claude.limits) do
            if not l.scope and l.used then
                local fresh = l.state == "fresh"
                local tint = fresh and colors[l.severity] or "on_surface/0.4"
                if l.windowLabel ~= "" then
                    table.insert(items, ui.label({ text = l.windowLabel, fontSize = 11, color = "on_surface/0.6" }))
                end
                table.insert(items, ui.progress({
                    progress = math.min(1, l.used / 100),
                    marker = fresh and l.elapsed and math.max(0, math.min(1, l.elapsed / 100)) or nil,
                    fill = tint,
                    track = "surface_container_high",
                    markerColor = "on_surface",
                    width = 36,
                    height = 6,
                    radius = 3,
                }))
                local pctLabel = { text = pct(l.used), fontSize = 12, fontWeight = "semibold" }
                if not fresh then
                    pctLabel.color = tint
                end
                table.insert(items, ui.label(pctLabel))
                table.insert(parts, groupLabel(claude) .. " " .. (l.windowLabel ~= "" and l.windowLabel .. " " or "")
                    .. pct(l.used) .. " (" .. (fresh and l.pace or "stale") .. ")")
            end
        end
    end
    for _, g in ipairs(usage.groups) do
        if g ~= claude then
            table.insert(parts, groupLabel(g) .. " " .. (g.cap and pct(g.cap) or "no reading")
                .. (g.error and " (" .. g.error .. ")" or ""))
        end
    end
    return ui.row({ align = "center", gap = 6, tooltip = table.concat(parts, " · ") }, items)
end

local function showError(msg)
    noctalia.log("usage: " .. msg)
    noctalia.state.set("usageError", msg)
    if not lastItems then
        barWidget.render(ui.row({ align = "center", gap = 6, tooltip = msg }, {
            ui.glyph({ name = "alert-circle", size = 16, color = colors.over }),
            ui.label({ text = "Plan usage", fontSize = 12, color = "on_surface/0.6" }),
        }))
        return
    end
    local usage = normalize(lastItems, os.time())
    usage.stale = true
    noctalia.state.set("usage", usage)
    barWidget.render(barTree(usage))
end

local function daemonFile()
    local home = noctalia.getenv("ALBEDO_HOME")
    return home ~= nil and home ~= "" and home .. "/daemon.json" or "~/.albedo/daemon.json"
end

local function refresh()
    if updating and os.time() - startedAt < 30 then
        return
    end
    updating = true
    startedAt = os.time()

    local raw, err = noctalia.readFile(daemonFile())
    local daemon = raw and noctalia.json.decode(raw) or nil
    if type(daemon) ~= "table" or not daemon.port or not daemon.token then
        updating = false
        showError("can't read albedo's daemon.json" .. (err and ": " .. err or ""))
        return
    end

    local started = noctalia.http({
        url = "http://127.0.0.1:" .. tostring(daemon.port) .. "/usage/quota",
        method = "GET",
        headers = { "Authorization: Bearer " .. daemon.token },
        follow_redirects = false,
    }, function(res)
        updating = false
        if not res.ok or res.status ~= 200 then
            showError("albedo answered " .. (res.ok and "HTTP " .. tostring(res.status) or "unreachable"))
            return
        end
        local data = noctalia.json.decode(res.body)
        if type(data) ~= "table" or type(data.items) ~= "table" then
            showError("bad response from albedo")
            return
        end
        local usage = normalize(data.items, os.time())
        if #usage.groups == 0 then
            showError("albedo has no quota readings yet")
            return
        end
        lastItems = data.items
        noctalia.state.set("usageError", "")
        noctalia.state.set("usage", usage)
        barWidget.render(barTree(usage))
    end)
    if not started then
        updating = false
        showError("http request to albedo refused")
    end
end

noctalia.state.watch("refresh", refresh)

function onClick()
    noctalia.togglePanel(panelId)
end

function onRightClick()
    refresh()
end

function update()
    noctalia.setUpdateInterval(60000)
    refresh()
end
