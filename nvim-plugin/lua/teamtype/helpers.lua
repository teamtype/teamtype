-- SPDX-FileCopyrightText: 2025 blinry <mail@blinry.org>
-- SPDX-FileCopyrightText: 2025 zormit <nt4u@kpvn.de>
-- SPDX-FileCopyrightText: 2026 Caleb Maclennan <caleb@alerque.com>
--
-- SPDX-License-Identifier: AGPL-3.0-or-later

local M = {}

-- Recursively scan up directories. If we find a .teamtype directory on any level, return its parent, and nil otherwise.
function M.find_directory (filename, marker)
    if vim.version().api_level < 12 then
        -- In Neovim 0.9, do it manually.
        local path = filename
        while true do
            if vim.fn.isdirectory(path .. "/" .. marker) == 1 then
                return path
            end
            local parent_path = vim.fn.fnamemodify(path, ":h")
            if parent_path == path then
                -- We can't progress further like this.
                return nil
            else
                path = parent_path
            end
        end
    else
        -- In Neovim 0.10, this function is available.
        return vim.fs.root(filename, marker)
    end
end

-- Convert LSP style ranges to Neovim style ranges
function M.compute_edit_range (bufnr, range, offset_encoding)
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
    return start_row, start_col, end_row, end_col
end

return M
