set nocompatible
set hidden
let s:root = fnamemodify(expand('<sfile>'), ':p:h:h:h')
execute 'source ' . fnameescape(s:root . '/.vim/plugin/pi-subagent.vim')

let s:xdg = $XDG_CACHE_HOME
let s:home = $HOME
let s:wildignore = &wildignore
let $XDG_CACHE_HOME = ''
let $HOME = tempname() . ' home with spaces'
set wildignore=**cache**

" One running transcript, found through the default <cache> path.
let s:session = $HOME . '/.cache/pi/subagent-views/session-42'
let s:log = s:session . '/scout-1.log'
call mkdir(s:session, 'p')
call writefile(['hello', 'world'], s:log)
call writefile([json_encode({
            \ 'scout-1': {'transcript': s:log, 'status': 'running', 'startedAt': 1},
            \ 'old-1': {'transcript': s:session . '/missing.log', 'status': 'done', 'startedAt': 0},
            \ })], s:session . '/registry.json')

call PiSubagent()
call assert_equal(2, winnr('$'), 'view opens in a split')
call assert_equal('terminal', &buftype, 'view runs in a terminal')
call assert_match('scout-1', bufname('%'), 'view is named after the subagent')
let s:buffer = bufnr('%')
let s:deadline = reltime()
while term_getline(s:buffer, 1) !=# 'hello' && reltimefloat(reltime(s:deadline)) < 5
    sleep 10m
endwhile
call assert_equal('hello', term_getline(s:buffer, 1), 'tail prints the transcript')
call assert_equal('world', term_getline(s:buffer, 2), 'tail prints the transcript')
call job_stop(term_getjob(s:buffer))
let s:deadline = reltime()
while winnr('$') > 1 && reltimefloat(reltime(s:deadline)) < 5
    sleep 10m
endwhile
call assert_equal(1, winnr('$'), 'view closes when tail exits')
call assert_false(bufexists(s:buffer), 'view buffer is wiped')

" A newer unrelated session must not win over the terminal's own pi process.
let s:other = $HOME . '/.cache/pi/subagent-views/session-99'
call mkdir(s:other, 'p')
call writefile(['other'], s:other . '/other-1.log')
call writefile([json_encode({
            \ 'other-1': {'transcript': s:other . '/other-1.log', 'status': 'running', 'startedAt': 2},
            \ })], s:other . '/registry.json')
call term_start(['sleep', '30'], {'curwin': 1})
let s:own = $HOME . '/.cache/pi/subagent-views/session-' . job_info(term_getjob(bufnr('%'))).process
call mkdir(s:own, 'p')
call writefile(['own'], s:own . '/own-1.log')
call writefile([json_encode({
            \ 'own-1': {'transcript': s:own . '/own-1.log', 'status': 'done', 'startedAt': 0},
            \ })], s:own . '/registry.json')
call PiSubagent()
call assert_equal(2, winnr('$'), 'own view opens in a split')
call assert_match('own-1', bufname('%'), 'terminal buffer prefers its own pi session')
call job_stop(term_getjob(bufnr('%')))
let s:deadline = reltime()
while winnr('$') > 1 && reltimefloat(reltime(s:deadline)) < 5
    sleep 10m
endwhile

call delete($HOME, 'rf')
let $XDG_CACHE_HOME = s:xdg
let $HOME = s:home
let &wildignore = s:wildignore
if !empty(v:errors)
    for s:error in v:errors | echomsg s:error | endfor
    cquit
endif
qa!
