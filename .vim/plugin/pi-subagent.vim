" Live views of pi subagent transcripts.
" The pi subagent extension mirrors each subagent to
" <cache>/pi/subagent-views/session-<pid>/<agent>-<n>.log plus registry.json.
if exists('g:loaded_pi_subagent_views')
    finish
endif
let g:loaded_pi_subagent_views = 1

command! -nargs=0 PiSubagent call PiSubagent()

" Leave Terminal-Job mode first (<Esc><Esc>); in a pi terminal Alt+S also works.
nnoremap <silent> <leader>lv :call PiSubagent()<CR>
tnoremap <silent> <M-s> <Cmd>call <SID>TerminalKey()<CR>

function! s:CacheRoot() abort
    let l:cache = $XDG_CACHE_HOME
    if l:cache ==# ''
        " expand('~/.cache') can be dropped by 'wildignore'.
        let l:cache = $HOME . '/.cache'
    endif
    return l:cache . '/pi/subagent-views'
endfunction

" Session of the pi process in BUFFER, falling back to the newest session.
function! s:SessionDir(buffer) abort
    let l:root = s:CacheRoot()
    let l:job = term_getjob(a:buffer)
    if type(l:job) == v:t_job && job_status(l:job) ==# 'run'
        let l:dir = l:root . '/session-' . job_info(l:job).process
        return filereadable(l:dir . '/registry.json') ? l:dir : ''
    endif
    let l:newest = ''
    let l:newest_time = -1
    for l:dir in glob(l:root . '/session-*', 1, 1)
        let l:registry = l:dir . '/registry.json'
        if filereadable(l:registry) && getftime(l:registry) > l:newest_time
            let l:newest = l:dir
            let l:newest_time = getftime(l:registry)
        endif
    endfor
    return l:newest
endfunction

function! s:StatusLabel(status) abort
    return get({'running': '● RUNNING', 'done': '✓ DONE', 'error': '✗ ERROR',
                \ 'aborted': '■ ABORTED'}, a:status, '? UNKNOWN')
endfunction

" Transcripts listed in DIR, running ones first.
function! s:Candidates(dir) abort
    let l:file = a:dir . '/registry.json'
    if !filereadable(l:file)
        return []
    endif
    try
        let l:registry = json_decode(join(readfile(l:file), "\n"))
    catch
        return []
    endtry
    if type(l:registry) != v:t_dict
        return []
    endif
    let l:items = []
    for l:key in keys(l:registry)
        let l:entry = l:registry[l:key]
        if type(l:entry) == v:t_dict && type(get(l:entry, 'transcript', 0)) == v:t_string
                    \ && filereadable(l:entry.transcript)
            call add(l:items, {'key': l:key, 'path': l:entry.transcript,
                        \ 'status': get(l:entry, 'status', 'unknown'),
                        \ 'started': get(l:entry, 'startedAt', 0)})
        endif
    endfor
    return sort(l:items, function('s:Compare'))
endfunction

function! s:Compare(a, b) abort
    let l:ar = a:a.status ==# 'running'
    let l:br = a:b.status ==# 'running'
    if l:ar != l:br
        return l:ar ? -1 : 1
    endif
    return a:b.started - a:a.started
endfunction

function! s:Pick(items) abort
    if len(a:items) == 1
        return a:items[0]
    endif
    let l:choices = []
    for l:i in range(len(a:items))
        call add(l:choices, (l:i + 1) . '. ' . s:StatusLabel(a:items[l:i].status)
                    \ . '  ' . a:items[l:i].key)
    endfor
    let l:index = inputlist(l:choices)
    return l:index >= 1 && l:index <= len(a:items) ? a:items[l:index - 1] : {}
endfunction

function! s:Open(item) abort
    vnew
    let l:buffer = bufnr('%')
    let l:window = win_getid()
    try
        call term_start(['tail', '-n', '+1', '-F', '--', a:item.path], {
                    \ 'curwin': 1,
                    \ 'term_name': 'subagent://' . a:item.key,
                    \ 'exit_cb': function('s:ViewExited', [l:window, l:buffer])})
    catch
        silent! bwipeout! l:buffer
        echohl ErrorMsg | echomsg v:exception | echohl None
        return
    endtry
    setlocal bufhidden=wipe
    startinsert
endfunction

function! s:ViewExited(window, buffer, job, status) abort
    " Defer cleanup until the terminal has finished processing its exit.
    call timer_start(0, function('s:ViewClosed', [a:window, a:buffer]))
endfunction

function! s:ViewClosed(window, buffer, timer) abort
    if win_id2win(a:window) > 0 && winnr('$') > 1
        call win_execute(a:window, 'close')
    endif
    if bufexists(a:buffer)
        execute 'silent! bwipeout!' a:buffer
    endif
endfunction

function! s:TerminalKey() abort
    if get(b:, 'vimagents_name', '') =~# '-pi\%(-\d\+\)\=$'
        call timer_start(0, {-> PiSubagent()})
    else
        " Keep Alt+S intact for everything else.
        call term_sendkeys(bufnr('%'), "\<Esc>s")
    endif
endfunction

function! PiSubagent() abort
    let l:dir = s:SessionDir(bufnr('%'))
    let l:items = l:dir ==# '' ? [] : s:Candidates(l:dir)
    if empty(l:items)
        echohl WarningMsg | echomsg 'no pi subagent transcripts found' | echohl None
        return
    endif
    let l:item = s:Pick(l:items)
    if !empty(l:item)
        call s:Open(l:item)
    endif
endfunction
