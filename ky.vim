" vim mapping and syntax to edit .ky files.
" This is sourced by bin/vi or .vimrc (if `set exrc`) for each *.ky buffer, so
" everything should be buffer-local.

" Hook saving to notify seq to reload the ky file.
" Even if you're editing an indirectly imported files, it should
" notice the change.
"
" Alternately, seq could use fsevents to notice the edit itself, but
" this seems lighter weight, but is vim-specific and less reliable.
"
" This could instead be `au BufWritePost <buffer> call s:Send()`
" but I think I like :w as a low level write.  But, I don't think other people
" use gz like I do, and maybe :w is not really useful, so maybe switch some
" day.

nmap <buffer> gz :call <SID>Send()<cr>
nmap <buffer> ZZ :call <SID>Send()<cr>:q<cr>

" Like :!, but don't do the "press ENTER to continue" prompt if it has no
" output.
function! s:ExecuteQuietly(cmd)
    " Without silent, the screen gets corrupted and needs redraw!
    silent let output = system(a:cmd)

    " This is the simpler way, just show the error as is.
    " if substitute(output, ' ', '', 'g') != ''
    "     echo output
    " endif

    " This is the fancy way, parse it into a qflist.
    " Use copen rather than cwindow, since cwindow only opens if there are
    " lines with a source position, and some errors don't have one.
    " Size it to fit the entries, up to copen's default of 10.
    if s:SetQuickfix(output)
        copen
        execute 'resize' min([s:ScreenRows(), 10])
    else
        cclose
    endif
endfunction

" Number of screen rows the current window's lines take, counting wrapping.
function! s:ScreenRows()
    if !&wrap
        return line('$')
    endif
    " textoff is the width of the number and sign columns.
    let width = winwidth(0) - getwininfo(win_getid())[0].textoff
    let rows = 0
    for line in getline(1, '$')
        let rows += max([1, (strdisplaywidth(line) + width - 1) / width])
    endfor
    return rows
endfunction

" Parse errors from Ky.reload and put them in a quickfix list.
function! s:SetQuickfix(output)
    let lines = split(a:output, "\n", 1)
    " remove source context lines, we can just jump to the source
    call filter(lines, 'v:val !~# ''^\s*$''')
    call filter(lines, 'v:val !~# ''^[0-9 ]\+|''')

    " Let Vim parse locations and associate them with existing buffers.
    " errorformat maps filename:line:column:message to quickfix fields;
    " cgetexpr applies it to an already captured list of output lines.
    " Lines that don't match still go in the list, just with no address.
    let errorformat = &l:errorformat
    try
        setlocal errorformat=%f:%l:%c:%m
        cgetexpr lines
    finally
        let &l:errorformat = errorformat
    endtry
    return !empty(lines)
endfunction

function! s:Send()
    silent w
    call s:ExecuteQuietly('build/opt/send --no-server-ok LState.reloadKy')
endfunction

" Syntax highlighting for .ky files.

syn clear
syn match kySection "^\(note\|control\|pitch\) \(generator\|transformer\):$"
syn match kySection "^\(val\|alias\|instrument\|tscore\):$"
hi kySection cterm=underline

syn keyword kyKeyword import imports
hi kyKeyword cterm=underline

syn region kyString start="'"  skip="''"  end="'" oneline
hi kyString ctermfg=DarkBlue
" Skip the definition LHS, since it can contain 's, but is not a symbol.  The
" LHS is a single word.  This goes after kyString, so it wins when both start
" at the beginning of the line.
syn match kyDefinition "^\S\+\ze\s*="

" This goes last, so 'kyDefinition' doesn't override it.
syn match kyComment "--.*$"
hi kyComment cterm=bold

" Merge in tscore syntax, for the tscore: section.  They're mostly compatible,
" the only sketchy thing is tscore uses "-strings, while ky uses '-strings.
" TODO Why?  I'm sure I thought about it...
" Unlet to get past tscore-syntax.vim's guard.
unlet! b:current_syntax
source <script>:h/tscore-syntax.vim

" Alternately, apply tscore syntax only within the tscore: section:
" unlet! b:current_syntax
" syn include @Tscore <script>:h/tscore-syntax.vim
" syn region kyTscore matchgroup=kySection start="^tscore:$"
"     \ end="^\ze[a-z ]\+:$" contains=@Tscore

let b:current_syntax = 'ky'

" Personal editing settings, e.g. ~/.vim/ftplugin/ky.vim.  This doesn't set
" filetype, so vim won't load it automatically.
runtime! ftplugin/ky.vim
