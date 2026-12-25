let g:mapleader = " "
let g:loaded_netrw = 1
let g:loaded_netrwPlugin = 1

set nocompatible
filetype plugin indent on
syntax on
set bg=light
set number
set expandtab
set shiftwidth=4 tabstop=4
set autoindent smartindent
set ignorecase smartcase
set incsearch
set noswapfile
set laststatus=2
set ttimeoutlen=0
set backspace=indent,eol,start
set autoread
set termguicolors
set guifont=Iosevka\ Custom\ Semi-Extended\ 17
set mouse=a
set wildmenu
set wildoptions=pum
set wildignore=**/.git/**,**/node_modules/**,**/dist/**,**/tmp/**,**/ios/**,**cache**,**/android/**,**/.next/**
set path=**
set splitbelow
set splitright
set signcolumn=yes
set clipboard=unnamedplus
set hidden
set nobackup
set nowritebackup
set list
set listchars=tab:▸\ ,trail:·
set fillchars=eob:\ ,vert:│
set showtabline=2
set completeopt=menuone,noinsert,fuzzy,popup,preview,noselect
set guicursor=a:block-blinkon0
set guioptions-=T
set guioptions-=m
set guioptions-=e

" Cursor change
"let &t_SI = "\e[6 q"
"let &t_SR = "\e[4 q"
"let &t_EI = "\e[2 q"

" General mappings
nnoremap - :VimExplorer<CR>
nnoremap ]q :cn<CR>
nnoremap [q :cp<CR>
xnoremap > >gv
xnoremap < <gv
xnoremap J :move '>+1<CR>gv=gv
xnoremap K :move '<-2<CR>gv=gv
nnoremap <leader>cp :let @+ = expand("%:.")<CR>
" <Esc><Esc> leaves Terminal-Job mode (<C-W>N is Vim's own key, works in older Vims)
tnoremap <Esc><Esc> <C-W>N
nnoremap <C-Left> :vertical resize -5<CR>
nnoremap <C-Right> :vertical resize +5<CR>
nnoremap <C-j> <cmd>cn<CR>
nnoremap <C-k> <cmd>cp<CR>
nnoremap g0 <cmd>call vimproject#tabfirst()<CR>
nnoremap g$ <cmd>call vimproject#tablast()<CR>
nnoremap gt <cmd>call vimproject#tabnext(v:count)<CR>
nnoremap gT <cmd>call vimproject#tabprev(v:count)<CR>
nnoremap <C-PageDown> <cmd>call vimproject#tabnext(v:count)<CR>
nnoremap <C-PageUp> <cmd>call vimproject#tabprev(v:count)<CR>
nnoremap <leader>tn <cmd>tabe<CR>

" Get highlight group
function! SynGroup()
    let l:s = synID(line('.'), col('.'), 1)
    echo synIDattr(l:s, 'name') . ' -> ' . synIDattr(synIDtrans(l:s), 'name')
endfun
command! Inspect call SynGroup()

" Home shell in the current window; the uppercase variant adds numbered shells
function! HomeShell(fresh) abort
    let shells = {}
    for info in getbufinfo()
        let shells[fnamemodify(info.name, ':t')] = info.bufnr
    endfor
    let name = 'bash-shell'
    if a:fresh
        if has_key(shells, name)
            let suffix = 2
            while has_key(shells, name . '-' . suffix)
                let suffix += 1
            endwhile
            let name = name . '-' . suffix
        endif
    elseif has_key(shells, name)
        let windows = win_findbuf(shells[name])
        if empty(windows)
            execute 'buffer ' . shells[name]
        else
            call win_gotoid(windows[0])
        endif
        startinsert
        return
    endif

    enew
    let buffer = bufnr('%')
    if term_start([&shell], {'curwin': 1, 'cwd': expand('~')}) <= 0
        execute 'silent! bwipeout! ' . buffer
        echohl ErrorMsg
        echomsg 'Could not start shell.'
        echohl None
        return
    endif
    setlocal bufhidden=hide
    execute 'file ' . fnameescape(name)
    startinsert
endfunction
nnoremap <silent> <leader>bs :call HomeShell(0)<CR>
nnoremap <silent> <leader>bS :call HomeShell(1)<CR>

" Terminal settings
augroup terminal_no_line_numbers
    autocmd!
    autocmd TerminalOpen * setlocal nonumber norelativenumber signcolumn=no nolist
augroup END

" Lazygit
if executable("lazygit")
    nnoremap <leader>lg :tabnew \| silent term ++curwin ++close lazygit<CR>
endif

" Indent
autocmd! BufEnter,BufWinEnter *.js,*.jsx,*.ts,*.tsx,*.json,*.rb,*.yml,*.html,*.css {
    set shiftwidth=2 tabstop=2
}

" Macros
autocmd! BufEnter,BufWinEnter *.js,*.jsx,*.ts,*.tsx {
    call setreg('c', "yoconsole.log('\<c-r>\"', \<c-r>\");\<esc>")
    call setreg('l', "y}Oconsole.log('\<c-r>\"', \<c-r>\");\<esc>")
    call setreg('t', "itry {\<CR>} catch (error) {\<CR>}\<esc>Vkk=")
    call setreg('p', "yothis.logger.debug('\<c-r>\"', \<c-r>\");\<esc>")
    call setreg('m', "y}Othis.logger.debug('\<c-r>\"', \<c-r>\");\<esc>")
}
autocmd! BufEnter,BufWinEnter *.py {
    call setreg('c', "yoprint('\<c-r>\"', \<c-r>\")\<esc>")
    call setreg('l', "y}Oprint('\<c-r>\"', \<c-r>\")\<esc>")
}

" Grepping
"set grepprg=grep\ -Rn\ --exclude-dir={node_modules,.git,dist,*cache*,android,ios,.next,.nx}
set grepprg=rg\ --column
set grepformat=%f:%l:%c:%m
nnoremap <leader>fg :grep!<space>

" Emoji selector
function! EmojiSelector()
    botright new
    call term_start([expand('~/dotfiles/projscripts/emoji-selector')], {'curwin': 1,
                \ 'exit_cb': function('s:EmojiSelectorExited', [bufnr('%')])})
    startinsert
endfunction
function! s:EmojiSelectorExited(buffer, job, status)
    call timer_start(0, {timer -> execute('silent! bwipeout! ' . a:buffer)})
endfunction
nnoremap <silent> <leader>fe :call EmojiSelector()<CR>

" Fuzzy file finder
function! FuzzyFileFinder()
    let l:tmpfile = tempname()
    let l:window = win_getid()
    let l:cmd = "find . -type d \\( -name node_modules -o -name .git -o -name dist -o -name *cache* -o -name android -o -name ios -o -name .next -o -name plugger -o -name .nx -o -name .serverless -o -name .venv -o -name .cdk \\) -prune -o -type f | fzf | sed 's/$/:0:0/' > " . shellescape(l:tmpfile)
    botright new
    resize 12
    call term_start([&shell, &shellcmdflag, l:cmd], {'curwin': 1,
                \ 'exit_cb': function('s:FuzzyFileFinderExited', [l:tmpfile, l:window, bufnr('%')])})
    startinsert
endfunction
function! s:FuzzyFileFinderExited(tmpfile, window, buffer, job, status)
    " Defer cleanup until the terminal has finished processing its exit.
    call timer_start(0, function('s:FuzzyFileFinderFinish', [a:tmpfile, a:window, a:buffer]))
endfunction
function! s:FuzzyFileFinderFinish(tmpfile, window, buffer, timer)
    try
        execute 'silent! bwipeout! ' . a:buffer
        if win_gotoid(a:window) && getfsize(a:tmpfile) > 0
            set efm=%f:%l:%c
            silent execute 'cfile ' . fnameescape(a:tmpfile)
        endif
    finally
        call delete(a:tmpfile)
    endtry
endfunction
nnoremap <leader>ff :call FuzzyFileFinder()<CR>

" Find files
function! FindFilesToQf(pattern)
    let l:cmd = "find . -type d \\( -name node_modules -o -name .git -o -name dist -o -name *cache* -o -name android -o -name ios -o -name .next -o -name plugger -o -name .nx \\) -prune -o -type f | grep -i " . shellescape(a:pattern)
    let l:lines = systemlist(l:cmd)
    if len(l:lines) == 0
        return
    endif
    let l:items = []
    for l:line in l:lines
        let l:item = {'filename': l:line, 'lnum': 1, 'col': 1}
        call add(l:items, l:item)
    endfor
    call setqflist([], ' ', {'items': l:items, 'title': 'Find Files: ' . a:pattern})
    cw
endfunction
command! -nargs=1 FindFiles call FindFilesToQf(<f-args>)
nnoremap <leader>fq :FindFiles<space>

" Git blame
function! GitBlameSelection()
    let line_start = getpos("'<")[1]
    let line_end = getpos("'>")[1]
    execute "silent! terminal sh -c \"echo '\e[38;5;1mBlame results:\e[0m' && ~/dotfiles/projscripts/git-blame-colored ".shellescape(expand("%"))." -L".line_start.",".line_end."\""
    setlocal nobuflisted
endfunction
function! GitBlameFile()
    execute "silent! terminal sh -c \"echo '\e[38;5;1mBlame results:\e[0m' && ~/dotfiles/projscripts/git-blame-colored ".shellescape(expand("%"))."\""
    setlocal nobuflisted
endfunction
xnoremap gb :<C-u>call GitBlameSelection()<CR>
nnoremap gb :call GitBlameFile()<CR>

" Open a scratch buffer (a:1 = 'above' | 'below' | 'left' | 'right'), returns the window id
function! OpenScratchBuffer(...)
    let l:dir = a:0 ? a:1 : 'above'
    execute get({'right': 'rightbelow vnew', 'left': 'leftabove vnew', 'below': 'below new'}, l:dir, 'above new')
    let l:win = win_getid()
    call win_execute(l:win, 'setlocal buftype=nofile bufhidden=hide noswapfile nobuflisted')
    return l:win
endfunction
nnoremap <silent> <leader>o :call OpenScratchBuffer('above')<CR>

" SQL: pick a database, complete its tables, compile the current file
let g:sql_database = ''

augroup SqlPicker
    autocmd!
    autocmd FileType sql call SqlPickerSetup()
augroup END

function! SqlPickerSetup() abort
    setlocal completefunc=SqlTableComplete
    nnoremap <silent> <buffer> <leader>pd :call PickDatabase()<CR>
    nnoremap <silent> <buffer> <leader>pb :call CompilePsqlFile()<CR>
endfunction

function! PickDatabase() abort
    let l:tmpfile = tempname()
    let l:cmd = '~/dotfiles/projscripts/list-psql-databases.sh | fzf > ' . shellescape(l:tmpfile)
    let l:origin = win_getid()
    botright new
    call term_start([&shell, &shellcmdflag, l:cmd],
                \ {'curwin': 1, 'exit_cb': function('s:PickDatabaseExited', [l:origin, l:tmpfile, bufnr('%')])})
    startinsert
endfunction
function! s:PickDatabaseExited(origin, tmpfile, buffer, job, status)
    " Defer until the terminal has flushed its last output.
    call timer_start(0, function('s:PickDatabaseFinish', [a:origin, a:tmpfile, a:buffer]))
endfunction
function! s:PickDatabaseFinish(origin, tmpfile, buffer, timer)
    let l:lines = filereadable(a:tmpfile) ? readfile(a:tmpfile) : []
    call delete(a:tmpfile)
    silent! execute 'bwipeout! ' . a:buffer
    call win_gotoid(a:origin)
    if !empty(l:lines)
        let g:sql_database = l:lines[0]
    endif
endfunction

let s:table_cache = {}

function! SqlTableComplete(findstart, base)
    if empty(g:sql_database)
        return a:findstart ? -3 : []
    endif
    if a:findstart
        let l:prefix = strpart(getline('.'), 0, col('.') - 1)
        return col('.') - 1 - strlen(matchstr(l:prefix, '\k*$'))
    endif
    if get(s:table_cache, 'database', '') !=# g:sql_database
        let l:cmd = 'DATABASE=' . shellescape(g:sql_database) . ' ~/dotfiles/projscripts/list-psql-database-tables.sh'
        let s:table_cache = {'database': g:sql_database, 'tables': systemlist(l:cmd)}
    endif
    if empty(a:base)
        return copy(s:table_cache.tables)
    endif
    let l:base = tolower(a:base)
    return filter(copy(s:table_cache.tables), 'tolower(v:val)[: len(l:base) - 1] ==# l:base')
endfunction

function! CompilePsqlFile() abort
    if empty(g:sql_database)
        echohl WarningMsg | echomsg 'Pick a database first' | echohl None
        return
    endif
    let l:cmd = 'DATABASE=' . shellescape(g:sql_database)
                \ . ' FILE=' . shellescape(expand('%'))
                \ . ' ~/dotfiles/projscripts/compile-psql-file.sh'
    let l:output = systemlist(l:cmd)
    let l:win = OpenScratchBuffer('right')
    if !empty(l:output)
        call setbufline(winbufnr(l:win), 1, l:output)
    endif
    call win_execute(l:win, 'setlocal nowrap nonumber norelativenumber')
endfunction

" Buffer to quickfix list
function! SelectionToQF()
  let startline = line("'<")
  let endline = line("'>")
  let lines = getline(startline, endline)
  if empty(lines)
    return
  endif
  let items = []
  for line in lines
    let m = matchlist(line, '\v^(\S+):(\d+):(\d+):(.*)')
    if !empty(m)
      call add(items, { 'filename': m[1], 'lnum': str2nr(m[2]), 'col': str2nr(m[3]), 'text': m[4] })
    else
      let m = matchlist(line, '\v^(\S+):(\d+):(.*)')
      if !empty(m)
        call add(items, { 'filename': m[1], 'lnum': str2nr(m[2]), 'col': 1, 'text': m[3] })
      endif
    endif
  endfor
  if !empty(items)
    call setqflist([], ' ', {'items': items, 'title': 'Selection to Quickfix'})
    cwindow
  endif
endfunction
xnoremap <silent> <leader>q :<C-u>call SelectionToQF()<CR>

" Statusline
let g:git_branch = ''
function! UpdateGitBranch()
    let l:branch = system('git rev-parse --abbrev-ref HEAD 2>/dev/null')
    if !v:shell_error
        let g:git_branch = ' '.trim(l:branch).' | '
    else
        let g:git_branch = ''
    endif
endfunction
function! GitBranch()
    return g:git_branch
endfunction
augroup GitBranchAutoUpdate
    autocmd!
    autocmd BufEnter,FocusGained * call UpdateGitBranch()
augroup END
function! FileName()
    return expand('%') == '' ? '[No Name]' : expand('%:.')
endfunction
function! CocStatus()
    let l:status = coc#status()
    if l:status == ''
        return ''
    endif
    return l:status.' | '
endfunction
set statusline=
set statusline+=%{GitBranch()}
set statusline+=%{FileName()}
set statusline+=\ %m
set statusline+=\ %r
set statusline+=%=
if executable('node')
    set statusline+=%{CocStatus()}
endif
set statusline+=%y
set statusline+=\ \|\ %l,%c

" Execute scripts
augroup ExecuteScripts
  autocmd!
  autocmd FileType bash,sh call ExecuteScriptsSetup()
augroup END
function! ExecuteScriptsSetup() abort
  nnoremap <silent> <buffer> <leader>b :call RunShellBuffer()<CR>
endfunction
function! RunShellBuffer() abort
  %y
  call OpenScratchBuffer()
  put
  %!sh
  redraw!
endfunction

" Plugins
let g:codeium_enabled = v:false
let g:plugins = [
    \ 'https://github.com/Ashik80/VimAgents',
    \ 'https://github.com/Ashik80/VimExplorer',
    \ 'https://github.com/Ashik80/vim-polyglot',
    \ 'https://github.com/Ashik80/VimProject',
    \ 'https://github.com/mhinz/vim-signify',
    \ 'https://github.com/nanotech/jellybeans.vim',
    \ 'https://github.com/neoclide/coc.nvim',
    \ 'https://github.com/SilentGlasses/colorhighlighter',
    \ 'https://github.com/tpope/vim-fugitive',
    \ ]

call plugger#setup(g:plugins)
nnoremap <silent> <leader>pu :call plugger#update()<CR>
nnoremap <silent> <leader>pc :call plugger#clean(g:plugins)<CR>

" Lsp settings
set tagfunc=CocTagFunc

let g:coc_enable_locationlist = 0
autocmd User CocLocationsChange CocList --normal location

function! ShowDocumentation()
    if CocAction('hasProvider', 'hover')
        call CocActionAsync('doHover')
    else
        call feedkeys('K', 'in')
    endif
endfunction

nnoremap <silent> K :call ShowDocumentation()<CR>
nnoremap <silent> <leader>gd <Plug>(coc-definition)
nnoremap <silent> grr <Plug>(coc-references)
nnoremap <silent> grn <Plug>(coc-rename)
nnoremap <silent> gra <Plug>(coc-codeaction-cursor)
nnoremap <silent> gO :CocList -I symbols<CR>
nnoremap <silent> ]d <Plug>(coc-diagnostic-next)
nnoremap <silent> [d <Plug>(coc-diagnostic-prev)
inoremap <silent> <C-k> <C-r>=CocActionAsync('showSignatureHelp')<CR>
nnoremap <silent><expr> <leader>e coc#float#close_all()
nnoremap <silent> <leader>dl :CocDiagnostics<CR>
nnoremap <silent> <leader>sr :CocRestart<CR>
nnoremap <silent><expr> <C-f> coc#float#has_scroll() ? coc#float#scroll(1) : "\<C-f>"
nnoremap <silent><expr> <C-b> coc#float#has_scroll() ? coc#float#scroll(0) : "\<C-b>"
inoremap <silent><expr> <C-f> coc#float#has_scroll() ? "\<c-r>=coc#float#scroll(1)\<cr>" : "\<Right>"
inoremap <silent><expr> <C-b> coc#float#has_scroll() ? "\<c-r>=coc#float#scroll(0)\<cr>" : "\<Left>"
vnoremap <silent><expr> <C-f> coc#float#has_scroll() ? coc#float#scroll(1) : "\<C-f>"
vnoremap <silent><expr> <C-b> coc#float#has_scroll() ? coc#float#scroll(0) : "\<C-b>"
inoremap <silent><expr> <c-x><c-o> coc#refresh()
inoremap <silent><expr> <CR> coc#pum#visible() ? coc#pum#confirm()
            \ : pumvisible() ? "\<C-y>"
            \ : "\<C-g>u\<CR>\<c-r>=coc#on_enter()\<CR>"

augroup coc-go-to-definition
    autocmd!
    autocmd BufEnter,BufWinEnter *.rb {
        nnoremap <silent> gd <Plug>(coc-definition)
    }
augroup END

augroup coc-formatting
    autocmd!
    autocmd BufWritePre *.go,*.js,*.jsx,*.ts,*.tsx,*.html,*.css call CocAction('format')
augroup END

" Formatter settings
function! FormatWithBlack()
    silent !black --quiet %
    redraw!
endfunction
augroup python-formatting
    autocmd!
    autocmd BufWritePost *.py call FormatWithBlack()
augroup END

" Git gutter
nnoremap <leader>gh :SignifyHunkDiff<CR>

" Color
let g:colorhighlighter_filetypes = [
      \ 'css', 'scss', 'sass', 'less', 'stylus',
      \ 'html', 'javascript', 'typescript', 'vim',
      \ 'jsx', 'tsx', 'json', 'yaml', 'conf', 'cpp'
      \ ]

" VimExplorer
" set runtimepath+=/home/ashik/src/vim-plugin/VimExplorer
let g:vimexplorer_show_hidden = 1
let g:vimexplorer_show_header = 0

" Highlights
" augroup Highlights
"     autocmd!
"     autocmd ColorScheme * hi DiagnosticError ctermfg=1 guifg=Red
"     autocmd ColorScheme * hi DiagnosticWarn ctermfg=3 guifg=Orange
"     autocmd ColorScheme * hi DiagnosticInfo ctermfg=4 guifg=LightBlue
"     autocmd ColorScheme * hi DiagnosticHint ctermfg=7 guifg=LightGrey
"     autocmd ColorScheme * hi DiagnosticUnderlineError cterm=underline gui=underline guisp=Red
"     autocmd ColorScheme * hi DiagnosticUnderlineWarn cterm=underline gui=underline guisp=Orange
"     autocmd ColorScheme * hi DiagnosticUnderlineInfo cterm=underline gui=underline guisp=LightBlue
"     autocmd ColorScheme * hi DiagnosticUnderlineHint cterm=underline gui=underline guisp=LightGrey
" 
"     autocmd ColorScheme * hi link CocErrorVirtualText DiagnosticError
"     autocmd ColorScheme * hi link CocWarningVirtualText DiagnosticWarn
"     autocmd ColorScheme * hi link CocInfoVirtualText DiagnosticInfo
"     autocmd ColorScheme * hi link CocHintVirtualText DiagnosticHint
"     autocmd ColorScheme * hi link CocErrorSign DiagnosticError
"     autocmd ColorScheme * hi link CocWarningSign DiagnosticWarn
"     autocmd ColorScheme * hi link CocInfoSign DiagnosticInfo
"     autocmd ColorScheme * hi link CocHintSign DiagnosticHint
" augroup END

colorscheme jellybeans

" jellybeans specific highlights
function! JellybeansHighlights() abort
    hi SignColumn guibg=NONE ctermbg=NONE
    hi Normal guibg=#000000 ctermbg=black
    hi NonText guibg=#000000 ctermbg=black
    " listchars (trails/tabs) otherwise get jellybeans' lighter #151515 background
    hi Whitespace guibg=#000000 ctermbg=black
    hi SpecialKey guibg=#000000 ctermbg=black
    hi LineNr guibg=NONE ctermbg=NONE
    hi Comment gui=NONE cterm=NONE
    hi StatusLine gui=NONE cterm=NONE guifg=#e8e8d3 guibg=NONE
    hi StatusLineNC gui=NONE cterm=NONE
    hi! link StatusLineTerm StatusLine
    hi! link StatusLineTermNC StatusLineNC
endfunction
call JellybeansHighlights()

function! ApplyTablineHighlights() abort
    let l:gui_fg = synIDattr(hlID('Normal'), 'fg#')
    let l:gui_bg = synIDattr(hlID('Normal'), 'bg#')
    let l:cterm_fg = synIDattr(hlID('Normal'), 'fg', 'cterm')
    let l:cterm_bg = synIDattr(hlID('Normal'), 'bg', 'cterm')
    hi TabLine term=NONE cterm=NONE ctermfg=243 ctermbg=234 gui=NONE guifg=#78786f guibg=#1a1a18
    hi TabLineFill term=NONE cterm=NONE ctermfg=243 ctermbg=234 gui=NONE guifg=#78786f guibg=#1a1a18
    let l:cmd = 'hi TabLineSel term=bold cterm=bold gui=bold'
    if !empty(l:gui_fg)
        let l:cmd .= ' guifg=' . l:gui_fg
    endif
    let l:cmd .= ' guibg=' . (empty(l:gui_bg) ? '#000000' : l:gui_bg)
    if !empty(l:cterm_fg)
        let l:cmd .= ' ctermfg=' . l:cterm_fg
    endif
    execute l:cmd . ' ctermbg=' . (empty(l:cterm_bg) ? '0' : l:cterm_bg)
endfunction
call ApplyTablineHighlights()
augroup ColorSchemeHighlights
    autocmd!
    autocmd ColorScheme * call JellybeansHighlights()
    autocmd ColorScheme * call ApplyTablineHighlights()
augroup END

" hi link htmlH1 Title
" hi mkdHeading ctermfg=1
" hi CocFloating ctermbg=0

" VimProject
" set runtimepath+=/home/ashik/src/vim-plugin/VimProject
cnoreabbrev <expr> tabmove getcmdtype() ==# ':' && getcmdline() ==# 'tabmove' ? 'VimProjectTabMove' : 'tabmove'
nnoremap <leader>lc :call VimProjectCreate('find ~/src ~/Documents ~/projscripts ~/postgresql ~/dotfiles -type d \( -name node_modules -o -name .git -o -name *cache* -o -name .venv -o -name .cxx -o -name .nx \) -prune -o -type d -print')<CR>
nnoremap <leader>lf :VimProjectWorkspaces<CR>
nnoremap <leader>lt :VimProjectTerm<CR>
nnoremap <leader>lT :VimProjectTermNew<CR>
nnoremap <leader>ls :VimProjectTermList<CR>
nnoremap <leader>ll :VimProjectLast<CR>
nnoremap <leader>lw :VimProjectOpen<CR>

" Rename tabs with the current working directory
function! TabNameFromCwd() abort
    let name = trim(system('basename ' . shellescape(getcwd())))
    if v:shell_error
        echohl ErrorMsg
        echomsg 'basename failed'
        echohl None
        return
    endif
    if empty(name)
        return
    endif
    execute 'VimProjectTabRename ' . name
endfunction
command! TabNameFromCwd call TabNameFromCwd()
nnoremap <leader>tr <cmd>TabNameFromCwd<CR>

" VimAgents
"set runtimepath+=/home/ashik/src/vim-plugin/VimAgents
nnoremap <leader>ap :VimAgent pi<CR>
nnoremap <leader>aP :VimAgentNew pi<CR>
nnoremap <leader>ac :VimAgent claude<CR>
nnoremap <leader>aC :VimAgentNew claude<CR>
nnoremap <leader>aa :VimAgentList<CR>
nnoremap <leader>ah :VimAgent hermes<CR>
nnoremap <leader>aH :VimAgentNew hermes<CR>
