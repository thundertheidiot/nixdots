--!nonstrict
local colors = { ok = "#80C080", warn = "#E0C070", over = "#E07070" }
local faint = "on_surface/0.6"
local data = nil
local errorText = ""
local open = false

local function section(l)
    local fresh = l.state == "fresh"
    local tint = fresh and colors[l.severity] or faint
    local note = l.resetsIn and ("resets in " .. l.resetsIn .. " · " .. l.resetsAt)
        or (l.state == "old" and "stale" or "no reset time")
    local children = {
        ui.row({ align = "center", gap = 8 }, {
            ui.label({ text = l.label, fontSize = 13, fontWeight = "semibold" }),
            ui.label({ text = l.windowLabel, fontSize = 11, color = faint }),
            ui.spacer({ flexGrow = 1 }),
            ui.label({
                text = l.used and string.format("%d%%", math.floor(l.used + 0.5)) or "—",
                fontSize = 13,
                fontWeight = "bold",
                color = tint,
            }),
        }),
    }
    if l.used then
        table.insert(children, ui.progress({
            progress = math.min(1, l.used / 100),
            marker = fresh and l.elapsed and math.max(0, math.min(1, l.elapsed / 100)) or nil,
            fill = tint,
            track = "surface_container_high",
            markerColor = "on_surface",
            height = 10,
            radius = 5,
        }))
    end
    table.insert(children, ui.row({ align = "center", gap = 8 }, {
        ui.label({
            text = l.used and (fresh and l.pace or "stale reading") or "no percentage",
            fontSize = 11,
            color = faint,
        }),
        ui.spacer({ flexGrow = 1 }),
        ui.label({ text = note, fontSize = 11, color = faint }),
    }))
    return ui.column({ gap = 8 }, children)
end

local function errorRow(text)
    return ui.row({ align = "center", gap = 6 }, {
        ui.glyph({ name = "alert-circle", size = 14, color = colors.over }),
        ui.label({ text = text, fontSize = 11, color = colors.over }),
    })
end

local function frame(children)
    panel.render(ui.column({
        padding = 18,
        gap = 14,
        flexGrow = 1,
        fill = "surface_container",
        radius = 18,
    }, children))
end

local function render()
    local status = "waiting for the first reading from albedo…"
    if errorText ~= "" then
        status = errorText
    end
    if not data then
        frame({
            ui.label({ text = "Plan usage", fontSize = 15, fontWeight = "semibold" }),
            ui.label({ text = status, fontSize = 12, color = errorText ~= "" and colors.over or faint }),
        })
        return
    end

    local updated = "updated " .. data.updated .. " via albedo"
    if errorText ~= "" then
        updated = updated .. " · " .. errorText
    elseif data.stale then
        updated = updated .. " · unreachable"
    end
    local header = {
        ui.row({ align = "center", gap = 8 }, {
            ui.glyph({
                name = "gauge",
                size = 18,
                color = data.severity and colors[data.severity] or faint,
            }),
            ui.label({ text = "Plan usage", fontSize = 15, fontWeight = "semibold" }),
            ui.spacer({ flexGrow = 1 }),
            ui.button({
                glyph = "refresh",
                variant = "ghost",
                controlSize = "sm",
                tooltip = "Refresh",
                onClick = function()
                    noctalia.state.set("refresh", os.time())
                end,
            }),
        }),
        ui.label({ text = updated, fontSize = 11, color = faint }),
    }
    local groups = {}
    for _, g in ipairs(data.groups) do
        local title = { ui.label({ text = g.name, fontSize = 14, fontWeight = "bold" }) }
        if g.tag then
            table.insert(title, ui.label({ text = g.tag, fontSize = 11, color = faint }))
        elseif g.plan then
            table.insert(title, ui.label({ text = g.plan, fontSize = 11, color = faint }))
        end
        table.insert(title, ui.spacer({ flexGrow = 1 }))
        if g.cap then
            table.insert(title, ui.label({
                text = string.format("%d%%", math.floor(g.cap + 0.5)),
                fontSize = 12,
                fontWeight = "bold",
                color = g.severity and colors[g.severity] or faint,
            }))
        end
        table.insert(groups, ui.row({ align = "center", gap = 8 }, title))
        if g.error then
            table.insert(groups, errorRow(g.error))
        end
        for _, l in ipairs(g.limits) do
            table.insert(groups, section(l))
        end
    end
    table.insert(header, ui.scroll({ flexGrow = 1, gap = 14 }, groups))
    frame(header)
end

noctalia.state.watch("usage", function(value)
    data = value
    if open then
        render()
    end
end)

noctalia.state.watch("usageError", function(value)
    errorText = value or ""
    if open then
        render()
    end
end)

function onOpen()
    open = true
    data = noctalia.state.get("usage") or data
    errorText = noctalia.state.get("usageError") or ""
    render()
end

function onClose()
    open = false
end
