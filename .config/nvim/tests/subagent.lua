local root = vim.fn.fnamemodify(arg[0], ':p:h:h')
package.path = root .. '/lua/?.lua;' .. package.path

local cache = vim.fn.tempname()
vim.env.XDG_CACHE_HOME = cache
local views = cache .. '/pi/subagent-views'

local job = vim.fn.jobstart({ 'sleep', '30' }, { term = true })
assert(job > 0, 'could not start terminal job')
local pid_dir = views .. '/session-' .. vim.fn.jobpid(job)
local running = pid_dir .. '/reviewer-1.log'
local done = pid_dir .. '/worker-1.log'
vim.fn.mkdir(pid_dir, 'p')
vim.fn.writefile({ 'running' }, running)
vim.fn.writefile({ 'done' }, done)
vim.fn.writefile({ vim.json.encode({
    ['reviewer-1'] = { agent = 'reviewer', transcript = running, status = 'running', startedAt = 2 },
    ['worker-1'] = { agent = 'worker', transcript = done, status = 'done', startedAt = 1 },
}) }, pid_dir .. '/registry.json')

local fallback_dir = views .. '/session-999'
vim.fn.mkdir(fallback_dir, 'p')
vim.fn.writefile({ 'old' }, fallback_dir .. '/old-1.log')
vim.fn.writefile({ vim.json.encode({
    ['old-1'] = { agent = 'old', transcript = fallback_dir .. '/old-1.log', status = 'done', startedAt = 1 },
}) }, fallback_dir .. '/registry.json')

local subagent = require('subagent')

assert(vim.fn.exists(':PiSubagent') == 2, 'PiSubagent command must be registered')
assert(vim.fn.maparg((vim.g.mapleader or '\\') .. 'lv', 'n') ~= '', 'leader mapping must be registered')
assert(vim.fn.maparg('<M-s>', 't') ~= '', 'Alt+S terminal mapping must be registered')

assert(subagent.session_dir(vim.api.nvim_get_current_buf()) == pid_dir,
    'terminal buffer must pick its own pi session')

local items = subagent.candidates(pid_dir)
assert(#items == 2, 'expected two candidates')
assert(items[1].key == 'reviewer-1', 'running transcript must come first')
assert(subagent.label(items[1]) == '● RUNNING  reviewer-1', 'wrong running label')
assert(subagent.label(items[2]) == '✓ DONE  worker-1', 'wrong done label')

vim.fn.delete(pid_dir, 'rf')
assert(subagent.session_dir(vim.api.nvim_get_current_buf()) == nil,
    'must not borrow another pi session from a terminal')
local normal = vim.api.nvim_create_buf(false, true)
vim.api.nvim_set_current_buf(normal)
assert(subagent.session_dir(normal) == fallback_dir, 'fallback must pick the newest session')
assert(#subagent.candidates(cache) == 0, 'missing registry must yield no candidates')

-- The default cache path must not depend on expand() and 'wildignore'.
local home = vim.fn.tempname()
local home_dir = home .. '/.cache/pi/subagent-views/session-42'
vim.env.XDG_CACHE_HOME = nil
vim.env.HOME = home
vim.fn.mkdir(home_dir, 'p')
vim.fn.writefile({ 'x' }, home_dir .. '/a-1.log')
vim.fn.writefile({ vim.json.encode({
    ['a-1'] = { transcript = home_dir .. '/a-1.log', status = 'running', startedAt = 1 },
}) }, home_dir .. '/registry.json')
assert(subagent.session_dir(normal) == home_dir, 'default cache path must use HOME')

local log = vim.fn.tempname()
vim.fn.writefile({ 'hello', 'world' }, log)
local before = #vim.api.nvim_list_wins()
subagent.open({ key = 'reviewer-1', path = log, status = 'running' })
assert(#vim.api.nvim_list_wins() == before + 1, 'no split opened')
assert(vim.api.nvim_buf_get_name(0) == 'subagent://reviewer-1', 'wrong view name')
assert(vim.bo.buftype == 'terminal', 'view must be a terminal')
assert(vim.wait(2000, function()
    local lines = vim.api.nvim_buf_get_lines(0, 0, -1, false)
    return lines[1] == 'hello' and lines[2] == 'world'
end), 'tail did not print the transcript')
vim.fn.jobstop(vim.b.terminal_job_id)
assert(vim.wait(2000, function() return #vim.api.nvim_list_wins() == before end),
    'view must close when tail exits')

vim.fn.jobstop(job)
vim.fn.delete(cache, 'rf')
print('subagent test passed')
