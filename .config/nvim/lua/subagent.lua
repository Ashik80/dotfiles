-- Live views of pi subagent transcripts.
-- The pi subagent extension mirrors each subagent to
-- <cache>/pi/subagent-views/session-<pid>/<agent>-<n>.log plus registry.json.
local M = {}

local status_label = {
    running = "● RUNNING",
    done = "✓ DONE",
    error = "✗ ERROR",
    aborted = "■ ABORTED",
}

local function cache_root()
    local cache = vim.env.XDG_CACHE_HOME
    if cache == nil or cache == "" then
        -- expand('~/.cache') returns nothing when 'wildignore' matches it.
        cache = (vim.env.HOME or vim.fn.expand("~")) .. "/.cache"
    end
    return cache .. "/pi/subagent-views"
end

-- Session of the pi process in BUF, falling back to the newest session.
function M.session_dir(buf)
    local root = cache_root()
    local job = vim.b[buf].terminal_job_id
    if type(job) == "number" and job > 0 then
        local ok, pid = pcall(vim.fn.jobpid, job)
        if ok and pid > 0 then
            local dir = root .. "/session-" .. pid
            return vim.fn.filereadable(dir .. "/registry.json") == 1 and dir or nil
        end
    end
    local newest, newest_time
    for name, kind in vim.fs.dir(root) do
        local registry = root .. "/" .. name .. "/registry.json"
        if kind == "directory" and vim.fn.filereadable(registry) == 1 then
            local mtime = vim.fn.getftime(registry)
            if newest_time == nil or mtime > newest_time then
                newest, newest_time = root .. "/" .. name, mtime
            end
        end
    end
    return newest
end

-- Transcripts listed in DIR, running ones first.
function M.candidates(dir)
    local registry_file = dir .. "/registry.json"
    if vim.fn.filereadable(registry_file) == 0 then
        return {}
    end
    local ok, registry = pcall(function()
        return vim.json.decode(table.concat(vim.fn.readfile(registry_file), "\n"))
    end)
    if not ok or type(registry) ~= "table" then
        return {}
    end
    local items = {}
    for key, entry in pairs(registry) do
        if type(entry) == "table" and type(entry.transcript) == "string"
            and vim.fn.filereadable(entry.transcript) == 1 then
            table.insert(items, {
                key = key,
                path = entry.transcript,
                status = entry.status or "unknown",
                started = entry.startedAt or 0,
            })
        end
    end
    table.sort(items, function(a, b)
        if (a.status == "running") ~= (b.status == "running") then
            return a.status == "running"
        end
        return a.started > b.started
    end)
    return items
end

function M.label(item)
    return (status_label[item.status] or "? UNKNOWN") .. "  " .. item.key
end

function M.open(item)
    vim.cmd("vnew")
    local buf = vim.api.nvim_get_current_buf()
    local win = vim.api.nvim_get_current_win()
    vim.bo[buf].bufhidden = "wipe"
    local job = vim.fn.termopen({ "tail", "-n", "+1", "-F", "--", item.path }, {
        on_exit = function()
            vim.schedule(function()
                if vim.api.nvim_win_is_valid(win) then
                    pcall(vim.api.nvim_win_close, win, true)
                elseif vim.api.nvim_buf_is_valid(buf) then
                    pcall(vim.api.nvim_buf_delete, buf, { force = true })
                end
            end)
        end,
    })
    if job <= 0 then
        pcall(vim.api.nvim_win_close, win, true)
        vim.notify("could not tail " .. item.path, vim.log.levels.ERROR)
        return
    end
    vim.api.nvim_buf_set_name(buf, "subagent://" .. item.key)
    vim.cmd("startinsert")
end

function M.run()
    local dir = M.session_dir(vim.api.nvim_get_current_buf())
    local items = dir and M.candidates(dir) or {}
    if #items == 0 then
        vim.notify("no pi subagent transcripts found", vim.log.levels.WARN)
        return
    end
    local index = 1
    if #items > 1 then
        local choices = {}
        for i, item in ipairs(items) do
            choices[i] = i .. ". " .. M.label(item)
        end
        index = vim.fn.inputlist(choices)
        if index < 1 then
            return
        end
    end
    M.open(items[index])
end

vim.api.nvim_create_user_command("PiSubagent", M.run, { desc = "View a pi subagent transcript" })
vim.keymap.set("n", "<leader>lv", M.run, { desc = "View pi subagent" })
vim.keymap.set("t", "<M-s>", function()
    if (vim.b.vimagents_name or ""):match("%-pi%-?%d*$") then
        vim.schedule(M.run)
    elseif vim.b.terminal_job_id then
        vim.api.nvim_chan_send(vim.b.terminal_job_id, "\27s")
    end
end, { desc = "View pi subagent" })

return M
