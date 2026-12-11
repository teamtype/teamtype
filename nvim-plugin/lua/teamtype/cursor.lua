-- SPDX-FileCopyrightText: 2024 blinry <mail@blinry.org>
-- SPDX-FileCopyrightText: 2024 zormit <nt4u@kpvn.de>
-- SPDX-FileCopyrightText: 2025 mbitard <code@bitard.fr>
--
-- SPDX-License-Identifier: AGPL-3.0-or-later

local M = {}

-- This variable is a table that maps user IDs to a list of cursors.
-- Each cursor has an URI, an LSP range, an optional name,
-- and, if we already created it, an optional extmark information,
-- (including the buffer number and the extmark id).
-- { user_id => {
--      name: string,
--      cursors: { uri, range, extmark: { bufnr: int, id: int}?}}
--    }
-- }
local user_cursors = {}
local cursor_namespace = vim.api.nvim_create_namespace("Teamtype")
local offset_encoding = "utf-32"
local cursor_timeout_ms = 300 * 1000
local following_user_id = nil

local function show_cursor_information(name, cursor)
    return (name or "Unknown user") .. " @ " .. vim.uri_to_fname(cursor.uri) .. ":" .. cursor.range.start.line + 1
end

-- https://www.reddit.com/r/neovim/comments/152bs5t/unable_to_render_comments_in_the_color_id_like/
vim.api.nvim_create_autocmd("ColorScheme", {
    pattern = "*",
    callback = function()
        vim.api.nvim_set_hl(0, "TeamtypeUsername", { fg = "#808080", ctermfg = 12 })
    end,
})
vim.api.nvim_exec_autocmds("ColorScheme", {})

local function is_forward(start_row, end_row, start_col, end_col)
    return (start_row < end_row) or (start_row == end_row and start_col <= end_col)
end

local function jump_to_user_id(user_id)
    local cursors = user_cursors[user_id].cursors
    local cursor = cursors[#cursors]
    if cursor == nil then
        following_user_id = nil
    else
        local location = {
            targetUri = cursor.uri,
            targetRange = cursor.range,
            targetSelectionRange = cursor.range,
        }
        -- In Neovim 0.11, jump_to_location was deprecated.
        if vim.version().api_level < 13 then
            vim.lsp.util.jump_to_location(location, offset_encoding, true)
        else
            vim.lsp.util.show_document(location, offset_encoding)
        end
    end
end

-- A new set of ranges means, we delete all existing ones for that user.
function M.set_cursor(uri, user_id, name, ranges)
    -- Find correct buffer to apply edits to.
    local bufnr = vim.uri_to_bufnr(uri)

    if user_cursors[user_id] then
        for _, user_cursor in ipairs(user_cursors[user_id].cursors) do
            if user_cursor.extmark then
                local old_id = user_cursor.extmark.id
                local old_bufnr = user_cursor.extmark.bufnr
                vim.api.nvim_buf_del_extmark(old_bufnr, cursor_namespace, old_id)
            end
        end
    end
    user_cursors[user_id] = { name = name, cursors = {} }

    if not vim.api.nvim_buf_is_loaded(bufnr) then
        -- TODO: Should we also implement a timeout here?
        for _, range in ipairs(ranges) do
            table.insert(user_cursors[user_id].cursors, { uri = uri, range = range, extmark = nil })
        end
    else
        for i, range in ipairs(ranges) do
            -- Convert from LSP style ranges to Neovim style ranges.
            local start_row, start_col, end_row, end_col

            -- _get_line_byte_from_position was removed in 0.13, while vim.range was added in 0.12.
            if vim.version().api_level < 14 then
                start_row = range.start.line
                start_col = vim.lsp.util._get_line_byte_from_position(bufnr, range.start, offset_encoding)
                end_row = range["end"].line
                end_col = vim.lsp.util._get_line_byte_from_position(bufnr, range["end"], offset_encoding)
            else
                local vim_range = vim.range.lsp(bufnr, range, offset_encoding)
                start_row = vim_range.start_row
                start_col = vim_range.start_col
                end_row = vim_range.end_row
                end_col = vim_range.end_col
            end

            -- If the range is backwards, swap the start and end positions.
            if not is_forward(start_row, end_row, start_col, end_col) then
                start_row, end_row = end_row, start_row
                start_col, end_col = end_col, start_col
            end

            -- If the range is empty, expand the highlighted range by 1 to make it visible.
            if start_row == end_row and start_col == end_col then
                local bytes_in_end_row = vim.fn.strlen(vim.fn.getline(end_row + 1))
                if bytes_in_end_row > end_col then
                    -- Note: Instead of 1, we should actually add the byte length of the character at this position.
                    end_col = end_col + 1
                elseif bytes_in_end_row > 0 then
                    -- This highlights the last character in the row.
                    start_col = start_col - 1
                end
            end

            local e = {
                start_row = start_row,
                start_col = start_col,
                end_row = end_row,
                end_col = end_col,
            }

            local virt_text = {}
            if i == 1 and name then
                virt_text = { { name, "TeamtypeUsername" } }
            end

            -- Try setting the extmark, ignore errors (which can happen at end of lines/buffers).
            pcall(function()
                local extmark_id = vim.api.nvim_buf_set_extmark(bufnr, cursor_namespace, e.start_row, e.start_col, {
                    hl_mode = "combine",
                    hl_group = "TermCursor",
                    end_col = e.end_col,
                    end_row = e.end_row,
                    virt_text = virt_text,
                })
                vim.defer_fn(function()
                    vim.api.nvim_buf_del_extmark(bufnr, cursor_namespace, extmark_id)
                    for _, user_cursor in ipairs(user_cursors[user_id].cursors) do
                        if user_cursor.extmark ~= nil and user_cursor.extmark.id == extmark_id then
                            -- If we find our own extmark_id, we can remove all ranges,
                            -- because they were all created at the same time.
                            user_cursors[user_id].cursors = {}
                            break
                        end
                    end
                end, cursor_timeout_ms)

                table.insert(
                    user_cursors[user_id].cursors,
                    { uri = uri, range = range, extmark = { id = extmark_id, bufnr = bufnr } }
                )
            end)
        end
    end
    if following_user_id == user_id then
        jump_to_user_id(user_id)
    end
end

-- Computes LSP-style ranges for a single selection defined by the two "corners" of the selection, given as 0-indexed positions.
-- anchor = { start_row, start_col }
-- active = { end_row, end_col }
local function compute_visual_ranges(anchor, active, bufnr)
    local start_row, start_col = anchor[1], anchor[2]
    local end_row, end_col = active[1], active[2]

    local ranges = {}

    if not is_forward(start_row, end_row, start_col, end_col) then
        -- TODO: Neovim will add 1 to end_col in make_given_range_params (because it's
        -- thought of as "exclusive").
        -- If our selection is backwards, and the "active end" is in the first column,
        -- we used to pass an end_col of "-1" here. This doesn't work in Neovim 0.13.
        -- So we just reverse the selection here, so that it always is "forwards".
        start_col, start_row, end_col, end_row = end_col, end_row, start_col, start_row
    end

    if vim.fn.mode() == "V" then
        -- If we're in linewise visual mode, expand the range to include the entire line(s).
        start_col = 0
        end_col = vim.fn.strlen(vim.fn.getline(end_row)) - 1

        -- On empty lines, prevent an end_col of -1.
        if end_col < 0 then
            end_col = 0
        end
    end

    if vim.fn.mode() == "v" or vim.fn.mode() == "V" then
        local range = vim.lsp.util.make_given_range_params(
            { start_row, start_col },
            { end_row, end_col },
            bufnr,
            offset_encoding
        ).range
        ranges = { range }
    elseif vim.fn.mode() == "" then
        -- We are in blockwise visual mode. Calculate the individual pieces.

        -- This calculation is a bit more involved, because Neovim forms a blockwise range visually, going by the
        -- "display cells", so that the range is always rectangular. We need to perform our own calculations with
        -- these display cells to make sure that we send out the same ranges.

        -- TODO: There are still some inconsistencies; when the cursor is inside a multi-column character, other lines might be too short.
        -- TODO: The row values that we get are in bytes. Does the code below expect "screen columns"?

        -- At this point, start_col and end_col are zero-indexed, in bytes, and related to the position in front of the cursor.

        local start_line = vim.fn.getline(start_row)
        local end_line = vim.fn.getline(end_row)

        local string_to_start = string.sub(start_line, 0, start_col)
        local string_to_end = string.sub(end_line, 0, end_col)

        -- These are the widths of the strings in "display cells".
        local cells_to_start = vim.fn.strdisplaywidth(string_to_start)
        local cells_to_end = vim.fn.strdisplaywidth(string_to_end)

        local smaller_cell = math.min(cells_to_start, cells_to_end)
        local larger_cell = math.max(cells_to_start, cells_to_end)

        local smaller_row = math.min(start_row, end_row)
        local larger_row = math.max(start_row, end_row)

        for row = smaller_row, larger_row do
            local bytes_start = vim.fn.virtcol2col(bufnr, row, smaller_cell + 1) - 1
            local bytes_end = vim.fn.virtcol2col(bufnr, row, larger_cell + 1) - 1

            if bytes_start ~= -1 then
                -- The line is not empty, add a range.
                local range = vim.lsp.util.make_given_range_params(
                    { row, bytes_start },
                    { row, bytes_end },
                    bufnr,
                    offset_encoding
                ).range
                table.insert(ranges, range)
            end
        end
    end

    return ranges
end

function M.track_cursor(bufnr, callback)
    vim.api.nvim_create_autocmd({ "CursorMoved", "CursorMovedI", "ModeChanged" }, {
        buffer = bufnr,
        callback = function(ev)
            local function is_visual(mode)
                return mode == "v" or mode == "V" or mode == ""
            end

            if ev.event == "ModeChanged" then
                -- We only care about this event when either leaving or entering visual mode, to send/clear the selection seen by peers.

                local was_visual = is_visual(vim.v.event["old_mode"])
                local now_visual = is_visual(vim.v.event["new_mode"])

                local entering = not was_visual and now_visual
                local leaving = was_visual and not now_visual

                if not (entering or leaving) then
                    return
                end
            end

            local ranges

            -- TODO: Split this code into multiple functions.
            if is_visual(vim.fn.mode()) then
                -- This is the "active end" that the protocol talks about.
                local end_row, end_col = unpack(vim.api.nvim_win_get_cursor(0))
                -- Whereas this corresponds the the "anchor" in other range data structures.
                local _, start_row, start_col = unpack(vim.fn.getpos("v"))

                -- When using getpos(), the column is 1-indexed, but we want it to be 0-indexed.
                start_col = start_col - 1

                ranges = compute_visual_ranges({ start_row, start_col }, { end_row, end_col }, bufnr)

                -- Add selections of multicursors.
                -- These hold the "active ends" of the selections.
                local multicursor_active_ns = vim.api.nvim_get_namespaces()["nvim.multicursor.cursor"]
                if multicursor_active_ns then
                    local extmarks_active = vim.api.nvim_buf_get_extmarks(0, multicursor_active_ns, 0, -1, {})

                    local multicursor_ns = vim.api.nvim_get_namespaces()["nvim.multicursor"]
                    local extmarks = vim.api.nvim_buf_get_extmarks(0, multicursor_ns, 0, -1, {})

                    for i = 1, #extmarks do
                        local multicursor_start_row = extmarks[i][2] + 1
                        local multicursor_start_col = extmarks[i][3]

                        local multicursor_end_row
                        local multicursor_end_col

                        -- When entering a visual selection without moving, the "active" extmarks
                        -- don't seem to be set. In this case, fall back to the regular cursor position.
                        if #extmarks_active == 0 then
                            multicursor_end_row = extmarks[i][2] + 1
                            multicursor_end_col = extmarks[i][3]
                        else
                            multicursor_end_row = extmarks_active[i][2] + 1
                            multicursor_end_col = extmarks_active[i][3]
                        end

                        local new_ranges = compute_visual_ranges(
                            { multicursor_start_row, multicursor_start_col },
                            { multicursor_end_row, multicursor_end_col },
                            bufnr
                        )
                        for _, new_range in ipairs(new_ranges) do
                            table.insert(ranges, new_range)
                        end
                    end
                end
            else
                local range = vim.lsp.util.make_range_params(0, offset_encoding).range
                ranges = { range }

                -- Add positions of multicursors.
                local multicursor_ns = vim.api.nvim_get_namespaces()["nvim.multicursor"]
                if multicursor_ns then
                    local extmarks = vim.api.nvim_buf_get_extmarks(0, multicursor_ns, 0, -1, {})

                    for _, extmark in ipairs(extmarks) do
                        -- The row returned by nvim_buf_get_extmarks is 0-indexed, but we want it to be 1-indexed/"mark indexed" for the make_given_range_params call.
                        local row = extmark[2] + 1
                        local col = extmark[3]

                        local extmark_range = vim.lsp.util.make_given_range_params(
                            { row, col },
                            { row, col },
                            bufnr,
                            offset_encoding
                        ).range

                        table.insert(ranges, extmark_range)
                    end
                end
            end

            callback(ranges)
        end,
    })
    -- Trigger the callback above once, to send initial cursor position.
    vim.api.nvim_exec_autocmds("CursorMoved", {})
end

local on_key_nsid = nil
local function unfollow_cursor()
    if following_user_id ~= nil then
        print("Unfollowed cursor")
        following_user_id = nil
        vim.on_key(nil, on_key_nsid)
    end
end

local function pick_cursor_menu(callback)
    local users = {}
    local descriptions = {}
    local max_width = 10
    local locations = {}
    for user_id, data in pairs(user_cursors) do
        local _, cursor = next(data.cursors)
        if cursor then
            local description = show_cursor_information(data.name, cursor)
            local desc_width = vim.fn.strdisplaywidth(description)
            if desc_width > max_width then
                max_width = desc_width
            end

            table.insert(descriptions, description)

            table.insert(users, user_id)
            table.insert(locations, {
                targetUri = cursor.uri,
                targetRange = cursor.range,
                targetSelectionRange = cursor.range,
            })
        end
    end

    if #users == 0 then
        print("No cursor available.")
    elseif #users == 1 then
        callback(users[1])
    else
        local buf = vim.api.nvim_create_buf(false, true)
        vim.api.nvim_buf_set_lines(buf, 0, -1, true, descriptions)
        vim.bo[buf].modifiable = false

        local opts = {
            relative = "cursor",
            width = max_width,
            height = #descriptions,
            col = 0,
            row = 1,
            anchor = "NW",
            style = "minimal",
            border = "single",
        }
        local win = vim.api.nvim_open_win(buf, true, opts)

        vim.api.nvim_buf_set_keymap(buf, "n", "<CR>", "", {
            callback = function()
                local line_number = vim.fn.line(".")
                vim.api.nvim_win_close(win, true)
                callback(users[line_number])
            end,
        })
        vim.api.nvim_buf_set_keymap(buf, "n", "<Esc>", "", {
            callback = function()
                vim.api.nvim_win_close(win, true)
            end,
        })
        vim.api.nvim_create_autocmd("BufLeave", {
            buffer = buf,
            callback = function()
                vim.api.nvim_win_close(win, true)
            end,
        })
    end
end

function M.follow_cursor()
    local callback = function(user_id)
        print("Following cursor")
        jump_to_user_id(user_id)
        following_user_id = user_id

        on_key_nsid = vim.on_key(function(_, typed)
            -- {typed} may be empty if the first argument is produced by non-typed key(s) or by the same typed key(s) that produced a previous {key}
            -- on_key is triggered even when the followee moves/types, but {typed} is empty in this case
            if following_user_id ~= nil and typed ~= nil and typed ~= "" then
                unfollow_cursor()
            end
        end)
    end
    pick_cursor_menu(callback)
end

function M.jump_to_cursor()
    local callback = function(user_id)
        jump_to_user_id(user_id)
    end
    pick_cursor_menu(callback)
end

function M.number_of_cursors()
    local count = 0
    for _, v in pairs(user_cursors) do
        if #v.cursors > 0 then
            count = count + 1
        end
    end
    return count
end

-- Returns a description of remote cursors that are known to us.
function M.short_cursor_description()
    local users = {}

    -- Build a structure using the values as keys, so they are de-duplicated.
    for _, data in pairs(user_cursors) do
        if #data.cursors > 0 then
            if not users[data.name] then
                users[data.name] = {}
            end
            for _, c in ipairs(data.cursors) do
                users[data.name][vim.fs.basename(vim.uri_to_fname(c.uri))] = true
            end
        end
    end

    -- Now, build a string that we can return.
    local user_list = {}

    for name, files in pairs(users) do
        local file_list = {}

        for file, _ in pairs(files) do
            table.insert(file_list, file)
        end

        table.insert(user_list, name .. " (" .. table.concat(file_list, ", ") .. ")")
    end

    return table.concat(user_list, ", ")
end

function M.list_cursors()
    local message = ""

    if next(user_cursors) == nil then
        message = "No cursors."
    else
        for _, data in pairs(user_cursors) do
            local name = data.name
            local cursors = data.cursors
            message = message .. (name or "") .. ":"
            if #cursors == 0 then
                message = message .. " No cursors"
            elseif #cursors == 1 then
                message = show_cursor_information(name, cursors[1])
            else
                message = message .. " Multiple cursors in " .. vim.uri_to_fname(cursors[1].uri)
            end
        end
    end

    return message
end

return M
