vim.g.mapleader = " "

vim.o.number = true
vim.o.expandtab = true
vim.o.shiftwidth = 4
vim.o.tabstop = 4
vim.o.smartindent = true
vim.o.ignorecase = true
vim.o.smartcase = true
vim.o.swapfile = false
vim.o.termguicolors = true
vim.o.wildignore = "**/.git/**,**/node_modules/**,**/dist/**,**/tmp/**,**/ios/**,**cache**,**/android/**,**/.next/**"
vim.o.path = "**"
vim.o.hlsearch = false
vim.o.splitbelow = true
vim.o.splitright = true
vim.o.signcolumn = "yes"
vim.o.clipboard = "unnamedplus"
vim.o.writebackup = false
vim.o.winborder = "solid"
vim.o.guicursor = ""
vim.o.guifont = "Iosevka Custom Semi-Extended, Noto Color Emoji:h17"
vim.o.listchars = "tab:▸ ,trail:·"
vim.o.list = true
vim.o.fillchars = "eob: "
vim.o.wildmenu = true
vim.o.wildoptions = "pum"
-- vim.o.autocomplete = true
vim.o.complete = vim.o.complete..',o'
vim.o.pumheight = 10
vim.opt.completeopt = { "menuone", "noinsert", "fuzzy", "popup", "preview" }
vim.opt.cursorline = true
vim.opt.cursorlineopt = "number"
vim.opt.showtabline = 2

local augroup = vim.api.nvim_create_augroup
local autocmd = vim.api.nvim_create_autocmd
local command = vim.api.nvim_create_user_command

-- Mappings
-- vim.keymap.set('n', '-', '<cmd>Ex<CR>')
vim.keymap.set('n', '-', '<cmd>VimExplorer<CR>')
vim.keymap.set({'v', 'x'}, '>', '>gv')
vim.keymap.set({'v', 'x'}, '<', '<gv')
vim.keymap.set({'v', 'x'}, 'J', ":move '>+1<CR>gv=gv")
vim.keymap.set({'v', 'x'}, 'K', ":move '<-2<CR>gv=gv")
vim.keymap.set('n', '<leader>cp', ':let @+ = expand("%:.")<CR>')
vim.keymap.set('n', '<leader>cap', ':let @+ = expand("%:p")<CR>')
vim.keymap.set('t', '<C-w>N', '<C-\\><C-n>')
vim.keymap.set('t', '<Esc><Esc>', '<C-\\><C-n>')
vim.keymap.set('t', '<C-w>w', '<C-\\><C-n><C-w>w')
vim.keymap.set('t', '<C-w><C-w>', '<C-\\><C-n><C-w>w')
vim.keymap.set('n', '<C-Left>', '<cmd>vertical resize -5<CR>')
vim.keymap.set('n', '<C-Right>', '<cmd>vertical resize +5<CR>')
vim.keymap.set('n', '<C-j>', '<cmd>cn<CR>')
vim.keymap.set('n', '<C-k>', '<cmd>cp<CR>')
vim.keymap.set('n', 'g0', '<cmd>call vimproject#tabfirst()<CR>')
vim.keymap.set('n', 'g$', '<cmd>call vimproject#tablast()<CR>')
vim.keymap.set('n', 'gt', '<cmd>call vimproject#tabnext(v:count)<CR>')
vim.keymap.set('n', 'gT', '<cmd>call vimproject#tabprev(v:count)<CR>')
vim.keymap.set('n', '<C-PageDown>', '<cmd>call vimproject#tabnext(v:count)<CR>')
vim.keymap.set('n', '<C-PageUp>', '<cmd>call vimproject#tabprev(v:count)<CR>')
vim.keymap.set('n', '<leader>tn', '<cmd>tabe<CR>')
vim.keymap.set('c', '<Down>', function()
  return vim.fn.pumvisible() == 1 and '<C-n>' or '<Down>'
end, { expr = true })
vim.keymap.set('c', '<Up>', function()
  return vim.fn.pumvisible() == 1 and '<C-p>' or '<Up>'
end, { expr = true })
vim.keymap.set("t", '<C-w>"', function()
  local reg = vim.fn.getcharstr()
  local text = vim.fn.getreg(reg)
  vim.api.nvim_chan_send(vim.b.terminal_job_id, text)
end, { desc = "Paste register into terminal" })

-- Grepping
-- vim.o.grepprg = "grep -Rn --exclude-dir={node_modules,.git,dist,*cache*,android,ios,.next,.nx}"
-- vim.o.grepformat = "%f:%l:%m"
-- vim.o.grepprg = "kot"
vim.o.grepprg = "rg --column"
vim.o.grepformat = "%f:%l:%c:%m"
vim.keymap.set('n', '<leader>fg', ':grep!<space>')

-- Terminal children edit prompts and Git messages in this Neovim instance.
local terminal_editor = vim.fn.stdpath('config') .. '/editor.lua'
vim.env.EDITOR = terminal_editor
vim.env.VISUAL = terminal_editor
vim.env.GIT_EDITOR = terminal_editor
vim.env.GIT_SEQUENCE_EDITOR = terminal_editor

-- Open terminal in a tab
command("Term", function()
    vim.cmd [[tabnew | terminal]]
end, {})

-- Home shell in the current window; the uppercase variant adds numbered shells
local function home_shell(fresh)
    local shells = {}
    for _, buf in ipairs(vim.api.nvim_list_bufs()) do
        shells[vim.fn.fnamemodify(vim.fn.bufname(buf), ":t")] = buf
    end
    local name = "bash-shell"
    if fresh then
        if shells[name] then
            local suffix = 2
            while shells[name .. "-" .. suffix] do
                suffix = suffix + 1
            end
            name = name .. "-" .. suffix
        end
    elseif shells[name] then
        local windows = vim.fn.win_findbuf(shells[name])
        if #windows == 0 then
            vim.api.nvim_set_current_buf(shells[name])
        else
            vim.api.nvim_set_current_win(windows[1])
        end
        vim.cmd("startinsert")
        return
    end

    local buf = vim.api.nvim_create_buf(false, true)
    vim.api.nvim_set_current_buf(buf)
    if vim.fn.termopen({ vim.o.shell }, { cwd = vim.fn.expand("~") }) <= 0 then
        vim.cmd("bwipeout! " .. buf)
        vim.notify("Could not start shell", vim.log.levels.ERROR)
        return
    end
    vim.bo[buf].bufhidden = "hide"
    vim.api.nvim_buf_set_name(buf, name)
    vim.cmd("startinsert")
end
vim.keymap.set("n", "<leader>bs", function() home_shell(false) end, { desc = "Home shell" })
vim.keymap.set("n", "<leader>bS", function() home_shell(true) end, { desc = "New home shell" })

-- Clean no name buffers
function clean_no_name_buffers()
    local current = vim.api.nvim_get_current_buf()
    local to_delete = {}

    for _, buf in ipairs(vim.api.nvim_list_bufs()) do
        if buf ~= current
            and vim.api.nvim_buf_is_valid(buf)
            and vim.api.nvim_buf_get_name(buf) == ""
            and vim.api.nvim_buf_line_count(buf) == 1
            and vim.api.nvim_buf_get_lines(buf, 0, 1, false)[1] == ""
        then
            table.insert(to_delete, buf)
        end
    end

    for _, buf in ipairs(to_delete) do
        vim.api.nvim_buf_delete(buf, { force = false })
    end
end
command("CleanNoNameBuffers", clean_no_name_buffers, {})

-- Restart config
command("Restart", function()
    vim.cmd[[ mksession! Session.vim | restart source Session.vim ]]
end, {})

-- Indent
augroup('JSIndent', { clear = true })
autocmd('FileType', {
    group = 'JSIndent',
    pattern = { 'javascript', 'typescript', 'javascriptreact', 'typescriptreact', "json", "css" },
    callback = function()
        vim.bo.tabstop = 2
        vim.bo.shiftwidth = 2
    end
})

-- Macros
local paste_from_reg = vim.api.nvim_replace_termcodes('<C-r>"', true, true, true)
local esc = vim.api.nvim_replace_termcodes('<ESC>', true, true, true)
local enter = vim.api.nvim_replace_termcodes('<CR>', true, true, true)
augroup('JSMacros', { clear = true })
autocmd('FileType', {
    group = 'JSMacros',
    pattern = { 'javascript', 'typescript', 'javascriptreact', 'typescriptreact' },
    callback = function()
        vim.fn.setreg("c", "yoconsole.log('" .. paste_from_reg .. "', " .. paste_from_reg .. ");" .. esc)
        vim.fn.setreg("l", "y}Oconsole.log('" .. paste_from_reg .. "', " .. paste_from_reg .. ");" .. esc)
        vim.fn.setreg("t", "itry {" .. enter .. "} catch (error) {" .. enter .. "}" .. esc .. "Vkk=")
    end
})
augroup('PythonMacros', { clear = true })
autocmd('FileType', {
    group = 'PythonMacros',
    pattern = { 'python' },
    callback = function()
        vim.fn.setreg('c', "yoprint('" .. paste_from_reg .. "', " .. paste_from_reg .. ")" ..esc)
        vim.fn.setreg('l', "y}Oprint('" .. paste_from_reg .. "', " .. paste_from_reg .. ")" ..esc)
    end
})

-- Create floating window
function create_window()
    local buf = vim.api.nvim_create_buf(false, true)
    local ui = vim.api.nvim_list_uis()[1]
    local width = math.floor(ui.width * 0.8)
    local height = math.floor(ui.height * 0.8)
    local win = vim.api.nvim_open_win(buf, true, {
        relative = "editor",
        width = width,
        height = height - 5,
        col = math.floor((ui.width - width) / 2),
        row = math.floor((ui.height - height) / 2),
        style = "minimal",
        border = "single",
    })
    vim.api.nvim_set_option_value("winhighlight", "Normal:Normal,FloatBorder:Normal", {
        win = win,
    })
    return buf, win
end

-- Emoji selector
local function emoji_selector()
    local buf, win = create_window()
    vim.fn.termopen({ vim.fn.expand('~/dotfiles/projscripts/emoji-selector') }, {
        on_exit = function()
            if vim.api.nvim_win_is_valid(win) then vim.api.nvim_win_close(win, true) end
            if vim.api.nvim_buf_is_valid(buf) then vim.api.nvim_buf_delete(buf, { force = true }) end
        end,
    })
    vim.cmd('startinsert')
end
vim.keymap.set('n', '<leader>fe', emoji_selector, { desc = 'Select emoji' })

-- Database picker
local state = {}

local function pick_database()
    local buf, win = create_window()
    local cmd = "~/dotfiles/projscripts/list-psql-databases.sh | fzf"
    vim.fn.termopen({ "/bin/sh", "-c", cmd}, {
        on_exit = function()
            local lines = vim.api.nvim_buf_get_lines(buf, 0, -1, false)
            if vim.api.nvim_win_is_valid(win) then vim.api.nvim_win_close(win, true) end
            if vim.api.nvim_buf_is_valid(buf) then vim.api.nvim_buf_delete(buf, { force = true }) end
            for i = #lines, 1, -1 do
                if lines[i] ~= "" then
                    state.database = lines[i]
                    return
                end
            end
        end,
    })
    vim.cmd('startinsert')
end

-- 'completefunc' for the picked database's tables (trigger with <C-x><C-u>)
local table_cache = {}

function _G.SqlTableComplete(findstart, base)
    if not state.database then
        return findstart == 1 and -3 or {}
    end
    if findstart == 1 then
        local line = vim.api.nvim_get_current_line()
        local col = vim.api.nvim_win_get_cursor(0)[2]
        return col - #(line:sub(1, col):match('[%w_]*$'))
    end
    if table_cache.database ~= state.database then
        local cmd = string.format('DATABASE=%s ~/dotfiles/projscripts/list-psql-database-tables.sh',
            vim.fn.shellescape(state.database))
        table_cache = { database = state.database, tables = vim.fn.systemlist(cmd) }
    end
    base = base:lower()
    return vim.tbl_filter(function(name)
        return name:lower():sub(1, #base) == base
    end, table_cache.tables)
end

-- Compile the current SQL file against the picked database
local function compile_psql_file()
    if not state.database then
        vim.notify('Pick a database first', vim.log.levels.WARN)
        return
    end
    local cmd = string.format('DATABASE=%s FILE=%s ~/dotfiles/projscripts/compile-psql-file.sh',
        vim.fn.shellescape(state.database), vim.fn.shellescape(vim.fn.expand('%')))
    local output = vim.fn.systemlist(cmd)
    open_scratch_buffer('right')
    vim.api.nvim_buf_set_lines(0, 0, -1, false, output)
    vim.wo.wrap = false
end

autocmd('FileType', {
    pattern = 'sql',
    callback = function()
        vim.keymap.set('n', '<leader>pd', pick_database, { buffer = true, desc = 'Pick database' })
        vim.keymap.set('n', '<leader>pb', compile_psql_file, { buffer = true, desc = 'Compile SQL file' })
        vim.bo.completefunc = 'v:lua.SqlTableComplete'
        vim.bo.omnifunc = '' -- runtime ftplugin sets sqlcomplete, which we don't want
    end,
})

-- Fuzzy finder
local function fuzzy_file_finder()
    local outputfile = vim.fn.tempname()
    local fzf_cmd = string.format("find . -type d \\( -name node_modules -o -name .git -o -name dist -o -name *cache* -o -name android -o -name ios -o -name .next -o -name plugger -o -name .nx -o -name .serverless -o -name .venv -o -name .cdk \\) -prune -o -type f | fzf > %s", outputfile)
    local origin_win = vim.api.nvim_get_current_win()
    local term_buf, term_win = create_window()
    vim.cmd("startinsert")
    vim.fn.termopen({ "/bin/sh", "-c", fzf_cmd }, {
        on_exit = function(job_id, code, event)
            local raw_lines = vim.fn.readfile(outputfile)
            vim.api.nvim_win_close(term_win, true)
            vim.api.nvim_buf_delete(term_buf, { force = true })
            local selected = nil
            for _, line in ipairs(raw_lines) do
                if line ~= "" then
                    selected = line
                    break
                end
            end
            if selected == nil then
                return
            end
            os.remove(outputfile)
            vim.api.nvim_set_current_win(origin_win)
            vim.cmd("edit " .. vim.fn.fnameescape(selected))
        end
    })
end
vim.keymap.set("n", "<leader>ff", fuzzy_file_finder, { noremap = true, silent = true })

-- Find files
local function find_files_to_qf(pattern)
    local cmd = "find . -type d \\( -name node_modules -o -name .git -o -name dist -o -name *cache* -o -name android -o -name ios -o -name .next -o -name .nx \\) -prune -o -type f | grep -i " .. vim.fn.shellescape(pattern)
    local lines = vim.fn.systemlist(cmd)
    if #lines == 0 then
        return
    end
    local items = {}
    for _, line in ipairs(lines) do
        table.insert(items, { filename = line, lnum = 1, col = 1 })
    end
    vim.fn.setqflist({}, " ", { items = items, title = "Find Files: " .. pattern })
    vim.cmd("cw")
end
command("FindFiles", function(opts)
    find_files_to_qf(opts.args)
end, { nargs = 1 })
vim.keymap.set("n", "<leader>fq", ":FindFiles<space>")

-- Git blame
local function git_blame_selection()
    local line_start = vim.fn.line("v")
    local line_end = vim.fn.line(".")
    local file = vim.fn.shellescape(vim.fn.expand("%"))
    local cmd = string.format(
        [[sh -c "echo '\033[1;31mBlame results:\033[0m' && ~/dotfiles/projscripts/git-blame-colored %s -L%d,%d"]], file, line_start, line_end
    )
    local term_buf = vim.api.nvim_create_buf(false, true)
    local term_win = vim.api.nvim_open_win(term_buf, true, {
        split = "below",
    })
    vim.fn.termopen({ "/bin/sh", "-c", cmd })
end
local function git_blame_file()
    local file = vim.fn.shellescape(vim.fn.expand("%"))
    local cmd = string.format([[sh -c "echo '\033[1;31mBlame results:\033[0m' && ~/dotfiles/projscripts/git-blame-colored %s"]], file)
    local term_buf = vim.api.nvim_create_buf(false, true)
    local term_win = vim.api.nvim_open_win(term_buf, true, {
        split = "below",
    })
    vim.fn.termopen({ "/bin/sh", "-c", cmd })
end
vim.keymap.set({'v', 'x'}, "gb", git_blame_selection, { noremap = true, silent = true })
vim.keymap.set('n', "gb", git_blame_file, { noremap = true, silent = true })

-- Open a scratch buffer (dir = "above" | "below" | "left" | "right")
function open_scratch_buffer(dir)
    local bufnr = vim.api.nvim_create_buf(false, true)
    local scratch_win = vim.api.nvim_open_win(bufnr, true, {
        split = dir or "above",
    })
    vim.api.nvim_win_set_buf(0, bufnr)
end
vim.keymap.set("n", "<leader>o", function() open_scratch_buffer("above") end, { noremap = true, silent = true })

-- Capture command output to clipboard
vim.api.nvim_create_user_command("Capture", function(opts)
  local output = vim.api.nvim_exec2(opts.args, { output = true }).output
  vim.fn.setreg("+", output)
  print("Copied command output to clipboard")
end, { nargs = "+" })

-- Buffer to quickfix list
local function selection_to_qf()
    local startline = vim.fn.line("v")
    local endline = vim.fn.line(".")
    local lines = vim.fn.getline(startline, endline)
    if #lines == 0 then
        return
    end
    local items = {}
    for i, line in ipairs(lines) do
        local path, lnum, col, text = line:match("^(%S+):(%d+):(%d+):(.*)")
        if path == nil then
            path, lnum, text = line:match("^(%S+):(%d+):(.*)")
            col = 1
        end
        if path then
            table.insert(items, { filename = path, lnum = tonumber(lnum), col = tonumber(col), text = text })
        end
    end
    if #items ~= 0 then
        vim.fn.setqflist({}, " ", { items = items, title = "Selection to Quickfix" })
    end
    vim.cmd("cw")
end
vim.keymap.set({"v", "x"}, "<leader>q", selection_to_qf, { noremap = true, silent = true })

-- Statusline
vim.g.git_branch = ''
local function update_git_branch()
    local handle = io.popen("git rev-parse --abbrev-ref HEAD 2>/dev/null")
    if handle then
        local branch = handle:read("*l")
        handle:close()
        if branch then
            vim.g.git_branch = ' ' .. vim.trim(branch) .. ' | '
        else
            vim.g.git_branch = ''
        end
    else
        vim.g.git_branch = ''
    end
end
function git_branch()
    return vim.g.git_branch
end
augroup('GitBranchAutoUpdate', { clear = true })
autocmd({ 'BufEnter', 'FocusGained' }, {
    group = 'GitBranchAutoUpdate',
    pattern = { '*' },
    callback = update_git_branch,
})
function file_name()
    local name = vim.fn.expand('%')
    return name == '' and '[No Name]' or vim.fn.expand('%:.')
end
function get_diagnostics()
    local errors = vim.diagnostic.get(0, { severity = { vim.diagnostic.severity.ERROR } })
    local warnings = vim.diagnostic.get(0, { severity = { vim.diagnostic.severity.WARN } })
    local info = vim.diagnostic.get(0, { severity = { vim.diagnostic.severity.INFO } })
    local hints = vim.diagnostic.get(0, { severity = { vim.diagnostic.severity.HINT } })
    local diagnostic = {}
    if #errors > 0 then
        table.insert(diagnostic, 'E:' .. #errors)
    end
    if #warnings > 0 then
        table.insert(diagnostic, 'W:' .. #warnings)
    end
    if #info > 0 then
        table.insert(diagnostic, 'I:' .. #info)
    end
    if #hints > 0 then
        table.insert(diagnostic, 'H:' .. #hints)
    end
    return table.concat(diagnostic, ' ')
end
vim.o.statusline = '%{v:lua.git_branch()}%{v:lua.file_name()} %m %r%=%{v:lua.get_diagnostics()} %y | %l,%c'

-- Execute scripts
augroup('ExecuteScripts', { clear = true })
autocmd('FileType', {
    group = 'ExecuteScripts',
    pattern = { 'bash', 'sh' },
    callback = function()
        vim.keymap.set('n', '<leader>b', function()
            vim.cmd('%y')
            open_scratch_buffer()
            vim.cmd('put')
            vim.cmd('%!sh')
        end, { noremap = true, silent = true })
    end
})

require('vim._core.ui2').enable()

-- Plugins
local plugins = {
    'https://github.com/Ashik80/VimAgents',
    'https://github.com/Ashik80/VimExplorer',
    'https://github.com/Ashik80/VimProject',
    'https://github.com/brenoprata10/nvim-highlight-colors',
    'https://github.com/lewis6991/gitsigns.nvim',
    'https://github.com/mason-org/mason.nvim',
    'https://github.com/MeanderingProgrammer/render-markdown.nvim',
    'https://github.com/nanotech/jellybeans.vim',
    'https://github.com/neovim/nvim-lspconfig',
    'https://github.com/tpope/vim-fugitive',
}
local plugger = require("plugger")
plugger.setup(plugins)
vim.keymap.set('n', '<leader>pu', plugger.update, { noremap = true, silent = true })
vim.keymap.set('n', '<leader>pc', function() plugger.clean(plugins) end, { noremap = true, silent = true })

-- LSP
require("mason").setup()
vim.lsp.enable({
    'basedpyright',
    'vtsls',
    'eslint',
    'gopls',
    'terraformls',
    'jdtls',
    'marksman',
})
vim.diagnostic.config({ virtual_text = true })

vim.keymap.set('n', '<leader>e', vim.diagnostic.open_float, { noremap = true, silent = true })
vim.keymap.set('n', 'grs', vim.lsp.buf.workspace_symbol, { noremap = true, silent = true })

autocmd('LspAttach', {
    callback = function (ev)
        local client = vim.lsp.get_client_by_id(ev.data.client_id)
        if client:supports_method("textDocument/completion") then
            vim.lsp.completion.enable(true, client.id, ev.buf, { autotrigger = true, })
        end
    end
})

-- Formatting
augroup('FormatPyWithBlack', { clear = true })
autocmd('BufWritePost', {
    group = 'FormatPyWithBlack',
    pattern = { '*.py' },
    callback = function()
        if vim.fn.executable('black') then
            vim.cmd('silent !black ' .. vim.fn.shellescape(vim.fn.expand('%')))
        end
    end
})
augroup('FormatJSWithPrettier', { clear = true })
autocmd('BufWritePost', {
    group = 'FormatJSWithPrettier',
    pattern = { '*.js', '*.jsx', '*.ts', '*.tsx' },
    callback = function()
        if vim.fn.executable('prettier') then
            vim.cmd('silent !prettier -w ' .. vim.fn.shellescape(vim.fn.expand('%')))
        end
    end
})

-- Git signs
vim.keymap.set('n', '<leader>gh', require('gitsigns').preview_hunk, { noremap = true, silent = true })

-- Colors
require('nvim-highlight-colors').setup({})

-- VimExplorer
-- vim.opt.runtimepath:append("/home/ashik/src/vim-plugin/VimExplorer")
vim.g.vimexplorer_show_hidden = 1
vim.g.vimexplorer_show_header = 0

-- Theme
-- vim.cmd [[ colorscheme default16 ]]
vim.cmd [[ colorscheme jellybeans ]]
vim.cmd [[
hi SignColumn guibg=NONE ctermbg=NONE
hi Normal guibg=NONE ctermbg=NONE
hi NonText guibg=NONE ctermbg=NONE
hi LineNr guibg=NONE ctermbg=NONE
hi Comment gui=NONE cterm=NONE
hi StatusLine gui=NONE cterm=NONE guifg=#e8e8d3 guibg=NONE
hi StatusLineNC gui=NONE cterm=NONE
]]

local function apply_tabline_highlights()
    local normal = vim.api.nvim_get_hl(0, { name = 'Normal', link = false })
    local buffer_bg = normal.bg or '#000000'
    local strip = '#1a1a18'
    local muted = '#78786f'
    vim.api.nvim_set_hl(0, 'TabLine', { fg = muted, bg = strip })
    vim.api.nvim_set_hl(0, 'TabLineFill', { fg = muted, bg = strip })
    vim.api.nvim_set_hl(0, 'TabLineSel', { fg = normal.fg, bg = buffer_bg, bold = true })
end
apply_tabline_highlights()
autocmd('ColorScheme', { callback = apply_tabline_highlights })

-- Sessionizer
-- require("sessionizer")

-- Compile
require("compile")

-- Clipboard support
require("clipper")

-- VimProject
-- vim.opt.runtimepath:append("/home/ashik/src/vim-plugin/VimProject")
vim.cmd([[cnoreabbrev <expr> tabmove getcmdtype() ==# ':' && getcmdline() ==# 'tabmove' ? 'VimProjectTabMove' : 'tabmove']])
vim.keymap.set("n", "<leader>lc", function()
    vim.fn.VimProjectCreate([[
    find ~/src ~/Documents ~/projscripts ~/postgresql ~/dotfiles \
        -type d \( -name node_modules -o -name .git -o -name *cache* -o -name .venv -o -name .cxx -o -name .nx \) \
        -prune -o -type d -print
    ]])
end, { desc = "Create or visit project" })
vim.keymap.set("n", "<leader>lf", "<cmd>VimProjectWorkspaces<CR>", { desc = "List workspaces" })
vim.keymap.set("n", "<leader>lt", "<cmd>VimProjectTerm<CR>", { desc = "Open project shell" })
vim.keymap.set("n", "<leader>lT", "<cmd>VimProjectTermNew<CR>", { desc = "New project shell" })
vim.keymap.set("n", "<leader>ls", "<cmd>VimProjectTermList<CR>", { desc = "List project shells" })
vim.keymap.set("n", "<leader>ll", "<cmd>VimProjectLast<CR>", { desc = "Last workspace" })
vim.keymap.set("n", "<leader>lw", function()
    vim.cmd('VimProjectOpen')
end, { desc = "Open saved project" })

-- Rename tabs with the current working directory
vim.api.nvim_create_user_command("TabNameFromCwd", function()
    vim.system({ "basename", vim.fn.getcwd() }, { text = true }, function(obj)
        if obj.code ~= 0 then
            vim.notify("basename failed: " .. (obj.stderr or ""), vim.log.levels.ERROR)
            return
        end
        local name = vim.trim(obj.stdout or "")
        if name == "" then return end
        vim.schedule(function()
            vim.cmd("VimProjectTabRename " .. name)
        end)
    end)
end, {})
vim.keymap.set('n', '<leader>tr', '<cmd>TabNameFromCwd<CR>')

-- VimAgents
-- vim.opt.runtimepath:append("/home/ashik/src/vim-plugin/VimAgents")
vim.keymap.set("n", "<leader>ap", "<cmd>VimAgent pi<CR>", { desc = "Pi" })
vim.keymap.set("n", "<leader>aP", "<cmd>VimAgentNew pi<CR>", { desc = "Pi new" })
vim.keymap.set("n", "<leader>ac", "<cmd>VimAgent claude<CR>", { desc = "Claude" })
vim.keymap.set("n", "<leader>aC", "<cmd>VimAgentNew claude<CR>", { desc = "Claude new" })
vim.keymap.set("n", "<leader>ah", "<cmd>VimAgent hermes<CR>", { desc = "Hermes" })
vim.keymap.set("n", "<leader>aH", "<cmd>VimAgentNew hermes<CR>", { desc = "Hermes new" })
vim.keymap.set("n", "<leader>aa", "<cmd>VimAgentList<CR>", { desc = "List agents" })

-- Live pi subagent transcript in a split (Alt+S inside a pi terminal)
require("subagent")
