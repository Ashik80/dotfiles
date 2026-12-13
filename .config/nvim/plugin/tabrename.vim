command! -nargs=1 TabRename let t:tab_name = <q-args> | redrawtabline

function! CustomTabline()
    let s = ''

    for i in range(tabpagenr('$'))
        let tabnr = i + 1
        let name = substitute(gettabvar(tabnr, 'tab_name', 'Tab ' . tabnr), '%', '%%', 'g')

        let s .= tabnr == tabpagenr() ? '%#TabLineSel#' : '%#TabLine#'
        let s .= '%' . tabnr . 'T ' . name . ' '
    endfor

    return s . '%#TabLineFill#%T'
endfunction

set tabline=%!CustomTabline()
"set showtabline=2
