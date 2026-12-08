" set options {{{1

set nocompatible

" term tweaks {{{2

for fn in range(13, 26) " {{{3
	exe "noremap <silent> <F" . fn . "> <Nop>"
	exe "noremap! <silent> <F" . fn . "> <Nop>"
endfor

if !has('nvim')
	if &term == "rxvt-unicode-256color" " {{{3
		" my urxvt supports sgr mouse reporting {{{4
		set ttymouse=sgr

		" cursor shape {{{4
		let &t_SI = "\<Esc>[5 q"
		let &t_SR = "\<Esc>[3 q"
		let &t_EI = "\<Esc>[2 q"

		" ctrl+pgup/down to switch tabs {{{4
		exe "set <F25>=\<Esc>[5^"
		exe "set <F26>=\<Esc>[6^"
		nmap <silent> <F25> <C-PageUp>
		nmap <silent> <F26> <C-PageDown>

		" fix keycodes {{{4
		exe "set <S-Up>=\<Esc>[a"
		exe "set <S-Down>=\<Esc>[b"
		exe "set <C-Left>=\<Esc>Od"
		exe "set <C-Right>=\<Esc>Oc"
		exe "set <A-n>=\<Esc>n"
		exe "set <F13>=\<Esc>[11$"
		exe "set <F14>=\<Esc>[12$"
		exe "set <F15>=\<Esc>[13$"
		exe "set <F16>=\<Esc>[14$"
		exe "set <F17>=\<Esc>[15$"
		exe "set <F18>=\<Esc>[17$"
		exe "set <F19>=\<Esc>[18$"
		exe "set <F20>=\<Esc>[19$"
		exe "set <F21>=\<Esc>[20$"
		exe "set <F22>=\<Esc>[21$"
		exe "set <F23>=\<Esc>[23$"
		exe "set <F24>=\<Esc>[24$"
		exe "set <Undo>="
		exe "set <Help>="
	endif

	if &term == "tmux-256color" " {{{3
		" tmux supports sgr mouse reporting {{{4
		set ttymouse=sgr

		" cursor shape {{{4
		let &t_SI = "\<Esc>[5 q"
		let &t_SR = "\<Esc>[3 q"
		let &t_EI = "\<Esc>[2 q"

		" focus reporting {{{4
		let &t_fe = "\<Esc>[?1004h"
		let &t_fd = "\<Esc>[?1004l"

		" ctrl+pgup/down to switch tabs {{{4
		exe "set <F25>=\<Esc>[5;5~"
		exe "set <F26>=\<Esc>[6;5~"
		nmap <silent> <F25> <C-PageUp>
		nmap <silent> <F26> <C-PageDown>

		" fix keycodes {{{4
		exe "set <A-n>=\<Esc>n"
		exe "set <F13>=\<Esc>[1;2P"
		exe "set <F14>=\<Esc>[1;2Q"
		exe "set <F15>=\<Esc>[1;2R"
		exe "set <F16>=\<Esc>[1;2S"
		exe "set <F17>=\<Esc>[15;2~"
		exe "set <F18>=\<Esc>[17;2~"
		exe "set <F19>=\<Esc>[18;2~"
		exe "set <F20>=\<Esc>[19;2~"
		exe "set <F21>=\<Esc>[20;2~"
		exe "set <F22>=\<Esc>[21;2~"
		exe "set <F23>=\<Esc>[23;2~"
		exe "set <F24>=\<Esc>[24;2~"
	endif
else " {{{3
	" cursor shape {{{4
	set guicursor=n-v-c-sm:block-Cursor,i-ci-ve:ver25-blinkoff500-blinkon500-Cursor,r-cr-o:hor20-blinkoff500-blinkon500-Cursor

	if &term == "rxvt-unicode-256color" " {{{3
		" ctrl+pgup/down to switch tabs {{{4
		nmap <silent> <F25> <C-PageUp>
		nmap <silent> <F26> <C-PageDown>
		tmap <silent> <F25> <C-PageUp>
		tmap <silent> <F26> <C-PageDown>
	endif
endif

" rxvt background switching {{{3
if &term == "rxvt-unicode-256color" " {{{3
	function! s:rxvt_bg() abort
		if &bg == "light"
			let $COLORFGBG = '0;default;15'
			if has('nvim')
				call v:lua.vim.api.nvim_ui_send("\33]10;black\7\33]11;white\7\33]12;black\7\33]708;white\7")
			else
				call echoraw("\33]10;black\7\33]11;white\7\33]708;white\7")
			endif
		else
			let $COLORFGBG = '15;default;0'
			if has('nvim')
				call v:lua.vim.api.nvim_ui_send("\33]10;white\7\33]11;black\7\33]12;white\7\33]708;black\7")
			else
				call echoraw("\33]10;white\7\33]11;black\7\33]708;black\7")
			endif
		endif
	endfunction
	augroup RxvtBg
		autocmd!
		autocmd OptionSet background call s:rxvt_bg()
	augroup END
endif

" fix C-Space mappings in terminal {{{3
map <C-@> <C-Space>

" terminal timeouts, etc. {{{3
set lazyredraw
set notimeout
set ttimeout
set ttimeoutlen=50
set ttyfast

set mouse=a
set mousemodel=popup_setpos
if has('nvim')
	" emulate clipboard=autoselect
	vmap <LeftRelease> "*ygv
	vmap <2-LeftRelease> "*ygv
	vmap <3-LeftRelease> "*ygv

	" no primary selection on Windows/WSL
	" (there is in Xwayland but is isolated from Windows)
	if $WSL == "1" && !empty($WAYLAND_DISPLAY)
		let g:clipboard = #{
			\ name: 'wl-copy-wsl',
			\ cache_enabled: 1,
			\ copy: {'+': ['wl-copy', '--type', 'text/plain'], '*': ['wl-copy', '--type', 'text/plain']},
			\ paste: {'+': ['wl-paste', '--no-newline'], '*': ['wl-paste', '--no-newline']},
		\ }
	endif
endif

" set terminal title regardless of whether it can be restored
set title

if has('gui_running') " {{{2
	set guifont=Fixed

	" make it look like no-gui vim {{{3
	set guioptions-=m " no menu
	set guioptions-=T " no toolbar
	set guioptions-=r " no right scrollbar
	set guioptions-=L " no left scrollbar
endif

" indent {{{2
set nocopyindent
set noautoindent
set nopreserveindent
set nojoinspaces
set shiftwidth=4
set smarttab
set softtabstop=-1 " use shiftwidth
set tabstop=4

" line wrap {{{2
set breakat=\ \	!@*-+;:,./?_
set breakindent
set breakindentopt=list:-1
set linebreak
set showbreak=↪\ 
set wrap

" visuals {{{2
set cursorlineopt=number,screenline
set fillchars=vert:│,fold:-
set foldlevelstart=99
set foldtext=
set list
set listchars=tab:┝\ ,trail:#,extends:→,precedes:←,nbsp:␣
set noshowmode
set shortmess+=I " no intro
set showcmd
set signcolumn=no
if exists('&winborder')
	set winborder=rounded
endif
if exists('&pumborder')
	let &pumborder = has('nvim') ? 'rounded' : 'round'
endif

" keep windows equally tiled {{{2
set equalalways
function s:equal_windows() abort
	let save_pos = getpos(".")
	let cur_tab = tabpagenr()
	tabdo let &cmdheight=&cmdheight?1:0 | wincmd =
	execute 'tabn ' . cur_tab
	call setpos('.', save_pos)
endfunction
autocmd VimResized * call s:equal_windows()

" search {{{2
set hlsearch
set ignorecase
set incsearch
set shortmess-=S " show number of matches
set smartcase

" location of tags, includes {{{2
set path=.,,
set tags+=./tags;

" completion {{{2
set completeopt=menu,menuone,longest,popup,fuzzy
set wildmenu
set wildmode=full:longest
set wildoptions=pum,fuzzy
set wildignore+=*.o,*.d,*.hi,*.beam,*.p_o,*.p_hi,*.pyc
set wildignore+=*/.git/*,*/.hg/*,*/.svn/*

" :grep {{{2
set grepprg=rg\ --vimgrep
set grepformat=%f:%l:%c:%m,%f:%l:%m

" disable 'E325: ATTENTION Found a swap file…' {{{2
" (I'm a 90s kid, I save manually by pressing F2 every 2 seconds, I don't need
" vim to warn me about other vim instances.)
set directory=

" CursorHold after half sec {{{2
" (would also affect swapfiles if we didn't disable them)
set updatetime=500

" other {{{2
set autoread
set backspace=indent,eol,start
set diffopt+=indent-heuristic,algorithm:histogram
set fileencodings=ucs-bom,utf-8,iso-8859-2
set formatoptions+=rj
set hidden
set scrolloff=10
set sessionoptions-=options
if exists('&smoothscroll')
	set smoothscroll
endif
set spelllang=en
set splitbelow
set splitright
if exists('&tabclose')
	set tabclose=left,uselast
endif
set tabpagemax=1000
set viewoptions-=options

" plugins {{{1

let mapleader = ","
let maplocalleader = "\\"

let g:NERDTreeHijackNetrw = 0
let g:PHP_default_indenting = 1
let g:fugitive_gitlab_domains = ['https://gitlab.freedesktop.org', 'https://salsa.debian.org']
let g:fugitive_legacy_commands = 0
let g:markdown_folding = 1
let g:netrw_browsex_viewer = "sensible-browser"
let g:netrw_http_cmd  = "curl"
let g:netrw_http_xcmd = "-LSsf -o"
let g:puppet_align_hashes = 0
let g:scala_scaladoc_indent = 1
let g:tcomment_mapleader1 = ''
let g:tex_comment_nospell = 1

" tagbar {{{2
let g:tagbar_autofocus=1
let g:tagbar_ctags_bin = "ctags"
let g:tagbar_left=1
let g:tagbar_type_elixir = {
	\ 'ctagstype' : 'Elixir',
	\ 'kinds' : [
		\ 'p:protocols',
		\ 'm:modules',
		\ 'e:exceptions',
		\ 'y:types',
		\ 'd:delegates',
		\ 'f:functions',
		\ 'c:callbacks',
		\ 'a:macros',
		\ 't:tests',
		\ 'i:implementations',
		\ 'o:operators',
		\ 'r:records'
	\ ],
	\ 'sro' : '.',
	\ 'kind2scope' : {
		\ 'p' : 'protocol',
		\ 'm' : 'module'
	\ },
	\ 'sort' : 0
\ }
let g:tagbar_type_markdown = {
	\ 'ctagstype' : 'markdown',
	\ 'ctagsbin' : 'markdown2ctags',
	\ 'ctagsargs' : '-f - --sort=yes --sro=##',
	\ 'kinds' : [
		\ 's:sections',
		\ 'i:images'
	\ ],
	\ 'sro' : '##',
	\ 'kind2scope' : {
		\ 's' : 'section'
	\ },
	\ 'sort' : 0
\ }

" airline {{{2
let g:airline_highlighting_cache = 1
let g:airline_theme="dark"
let g:airline_theme_patch_func = 'AirlineThemePatch'
function! AirlineThemePatch(palette)
	if g:airline_theme == 'dark'
		for colors in values(a:palette.inactive)
			let colors[0] = '#080808'
			let colors[1] = '#bcbcbc'
			let colors[2] = 232
			let colors[3] = 250
		endfor
		for colors in values(a:palette.inactive_modified)
			let colors[0] = '#870000'
			let colors[2] = 88
		endfor
	endif
endfunction
let g:airline_symbols_ascii = 1
let g:airline_symbols = {}
let g:airline_symbols.maxlinenr = ''
let g:airline_symbols.linenr = ':'
let g:airline_left_sep = ''
let g:airline_right_sep = ''
let g:airline#extensions#tagbar#enabled = 0
let g:airline#extensions#branch#enabled = 0
let g:airline#extensions#tabline#enabled = 0
let g:airline#extensions#fugitiveline#enabled = 0
let g:airline#extensions#searchcount#enabled = 0
let g:airline_filetype_overrides = #{
	\ NvimTree: [ 'tree', '' ],
\ }
function! VimrcAirlineFileshorten()
	" other airline parts have their own width heuristics and usually all fit within 35 columns…
	let width_available = airline#util#winwidth() - 35
	let name = bufname("%")

	let short_name = name
	let shorten_len = 5
	while len(short_name) > width_available && shorten_len > 0
		let short_name = pathshorten(name, shorten_len)
		let shorten_len -= 1
	endwhile

	return short_name
endfunction
function! s:AirlineInit()
	call airline#parts#define_raw('fileshorten', '%n:%{VimrcAirlineFileshorten()}%m')
	let spc = g:airline_symbols.space
	let g:airline_section_c = airline#section#create(['%<', 'fileshorten', spc, 'readonly'])
	let g:airline_section_z = airline#section#create(['windowswap', 'obsession', '%3p%%'.spc, 'linenr', 'maxlinenr', spc.': %c%V'])
endfunction
autocmd User AirlineAfterInit call s:AirlineInit()
function! s:AirlineAfterTheme()
	" StatusLine colors combine with airline colors since nvim 0.11
	hi StatusLine cterm=NONE gui=NONE
	hi StatusLineNC cterm=NONE gui=NONE
	hi StatusLineTerm cterm=NONE gui=NONE
	hi StatusLineTermNC cterm=NONE gui=NONE
endfunction
autocmd User AirlineAfterTheme call s:AirlineAfterTheme()

" vimwiki {{{2
let g:taskwiki_disable_concealcursor = 1
let g:taskwiki_sort_order = 'status+,end+,due+,priority-'
let g:vimwiki_auto_chdir = 1
let g:vimwiki_autowriteall = 0
let g:vimwiki_conceal_pre = 1
let g:vimwiki_emoji_enable = 0
let g:vimwiki_folding = 'expr'
let g:vimwiki_global_ext = 0
let g:vimwiki_key_mappings = {}
let g:vimwiki_key_mappings['table_mappings'] = 0
let g:vimwiki_list = [{}]
let g:vimwiki_list[0].auto_tags = 1
let g:vimwiki_list[0].links_space_char = '-'
let g:vimwiki_list[0].listsym_rejected = 'D'
let g:vimwiki_list[0].listsyms = ' WSX'
let g:vimwiki_list[0].listsyms_propagate = 0
let g:vimwiki_list[0].name = 'taskwiki'
let g:vimwiki_list[0].path = '~/taskwiki'

" vim-visual-multi {{{2
let g:VM_maps = {}
let g:VM_maps["Add Cursor Down"] = ''
let g:VM_maps["Add Cursor Up"] = ''
let g:VM_maps["Select l"] = ''
let g:VM_maps["Select h"] = ''
let g:VM_mouse_mappings = 1

" vim-sleuth {{{2
let g:sleuth_gitcommit_heuristics = 0
function! ExcludeBufferFromDiscovery(path, src)
	if a:src ==# 'sleuth'
		let bufnr = bufnr(a:path)
		if bufnr != -1 && getbufvar(bufnr, 'editorconfig') ==# v:false
			return '1'
		endif
	endif
	return ''
endfunction
" FIXME: drop vim-sleuth in favor of guess-indent.nvim or indent-o-matic as
" vim-sleuth is not maintained anymore and conflicts with neovim's own
" editorconfig implementation

" snippets {{{2
let g:snips_name = 'Tomáš Janoušek'
let g:snips_email = 'tomi@nomi.cz'
let g:snips_author = 'liskin'
let g:snips_github = "https://github.com/liskin"

" limelight (hyperfocus-writing) {{{2
" see also ~/.nvim/init/plug_zenmode.lua
let g:limelight_conceal_ctermfg = 242
let g:limelight_priority = -1

" old-style debian vim addons {{{2
set runtimepath+=/usr/share/vim/addons

" resolve symlinks before filetype detection and LSP {{{2
runtime plugin/canon_filename.vim

" ft, syn {{{2
filetype plugin indent on
syntax on

" optional builtin plugins
if has('nvim')
	packadd nvim.difftool
	packadd nvim.tohtml
	packadd nvim.undotree
endif

" run autocmds in group FileTypeEarly before the FileType autocmd that
" enables LSP or Treesitter; makes it possible to set b:lsp_disabled or
" b:treesitter_disabled from projectrc
if has('nvim')
	augroup FileTypeEarly
	augroup END
	autocmd FileType * doautocmd <nomodeline> FileTypeEarly BufRead
	autocmd FileType * doautocmd <nomodeline> FileTypeEarly FileType
endif

" detect background colour, load my colourscheme {{{2
set bg&
colorscheme liskin " see ~/.vim/colors/liskin.vim

" autocmds {{{1

" open quickfix windows automatically {{{2
" (neotest invokes doautocmd without supplying the pattern, so vim uses the
" full path to the current buffer, and that always starts with a slash —
" ignore that so neotest doesn't auto-open quickfix windows)
autocmd QuickFixCmdPost [^l]* nested if expand("<amatch>") !~ "^/" | cwindow | endif
autocmd QuickFixCmdPost l* nested lwindow

" autoclose preview windows {{{2
autocmd CompleteDone * if pumvisible() == 0 | pclose | endif

" when editing a file, always jump to the last cursor position {{{2
" see :help last-position-jump
autocmd BufReadPost *
	\ if line("'\"") >= 1 && line("'\"") <= line("$") && &ft !~# 'commit'
	\ |   exe "normal! g`\""
	\ | endif

" ft-specifics {{{2
autocmd FileType alex setlocal tw=78 et
autocmd FileType c setlocal tw=78 path=.,/usr/include,,
autocmd FileType cabal setlocal tw=78 et
autocmd FileType cpp setlocal tw=78 path=.,/usr/include,,
autocmd FileType dot setlocal ai
autocmd FileType erlang setlocal formatoptions-=t formatoptions+=crql suffixesadd+=.erl path+=**
autocmd FileType gitcommit setlocal ai et spell spelllang=en
autocmd FileType happy setlocal tw=78 et
autocmd FileType haskell setlocal tw=78 et
autocmd FileType html setlocal indentkeys&
autocmd FileType lhaskell setlocal tw=78 ai et
autocmd FileType markdown setlocal ai et tw=78
autocmd FileType meson setlocal et
autocmd FileType perl setlocal isfname-=- formatoptions-=t formatoptions+=crql
autocmd FileType php setlocal indentkeys&
autocmd FileType python setlocal tw=100 formatoptions-=t formatoptions+=l
autocmd FileType rst setlocal tw=78
autocmd FileType sgml setlocal indentkeys&
autocmd FileType svn setlocal tw=78 et
autocmd FileType tex compiler tex
autocmd FileType tex setlocal ai tw=78
autocmd FileType tex setlocal comments=:%%,:%
autocmd FileType tex,lhaskell syn region texZone start="\\begin{[a-z]\+code}" end="\\end{[a-z]\+code}\|%stopzone\>"
autocmd FileType tex,lhaskell syn region texZone start="\\begin{alltt}" end="\\end{alltt}\|%stopzone\>"
autocmd FileType tex,lhaskell syn region texZone start="\\begin{minted}" end="\\end{minted}\|%stopzone\>"
autocmd FileType tex,lhaskell syn region texZone start="\\begin{ndoc}" end="\\end{ndoc}\|%stopzone\>"
autocmd FileType text setlocal tw=78 ai
autocmd FileType xhtml setlocal indentkeys&
autocmd FileType xml setlocal indentkeys&
autocmd BufNewFile,BufRead *.hsc setlocal ft=haskell
autocmd BufNewFile,BufRead PULLREQ_EDITMSG setlocal ft=gitcommit
autocmd BufNewFile,BufRead /dev/shm/pass.* set viminfo= noswapfile noundofile et
autocmd BufNewFile,BufRead Jenkinsfile setf groovy
autocmd BufNewFile,BufRead */.config/git/include/* setf gitconfig
augroup FileTypeEarly
	autocmd FileType html.jinja let b:treesitter_plus_regex=1
augroup END

" fix for `gh pr merge` subject edit
autocmd BufNewFile,BufRead /tmp/[0-9]\+.md setlocal nofixeol

" disable LSP before it's attached to the buffer
autocmd FileType * if expand("<afile>:p") =~ glob2regpat("/dev/shm/pass.*") | let b:lsp_disabled = 1 | endif

" key maps {{{1

nnoremap <silent> <F1> <Cmd>FzfLua helptags<CR>
inoremap <silent> <F1> <Cmd>FzfLua helptags<CR>
nnoremap <silent> <F13> <Cmd>FzfLua keymaps<CR>
inoremap <silent> <F13> <Cmd>FzfLua keymaps<CR>

nnoremap <silent> <F2> <Cmd>w!<CR>
inoremap <silent> <F2> <Cmd>w!<CR>

" see ~/.nvim/init/lsp.lua
nnoremap <silent> <F5> <Cmd>LspInlayToggle<CR>
inoremap <silent> <F5> <Cmd>LspInlayToggle<CR>
nnoremap <silent> <F17> <Cmd>LspReferenceHighlightsToggle<CR>
inoremap <silent> <F17> <Cmd>LspReferenceHighlightsToggle<CR>

if has('nvim')
	nnoremap <silent> <F6> <Cmd>Trouble diagnostics toggle<CR>
	inoremap <silent> <F6> <Cmd>Trouble diagnostics toggle<CR>

	" see ~/.nvim/init/diagnostic.lua
	nnoremap <silent> <F18> <Cmd>LspLinesToggle<CR>
	inoremap <silent> <F18> <Cmd>LspLinesToggle<CR>
endif

if has('nvim')
	nnoremap <silent> <F7> <Cmd>CodeCompanionChat Toggle<CR>
	vnoremap <silent> <F7> <Cmd>CodeCompanionChat Add<CR>
	noremap <silent> <F19> <Cmd>CopilotChatToggle<CR>
	cabbrev cc CodeCompanion
	cabbrev CC CopilotChat
endif

nnoremap <silent> <F8> <Cmd>TagbarToggle<CR>
inoremap <silent> <F8> <Cmd>TagbarToggle<CR>

if has('nvim')
	nnoremap <silent> <F20> <Cmd>Trouble symbols toggle<CR>
	inoremap <silent> <F20> <Cmd>Trouble symbols toggle<CR>
endif

if has('nvim')
	nnoremap <silent> <F9> <Cmd>lua vim.lsp.codelens.run()<CR>
	nnoremap <silent> <F21> <Cmd>LspCodeLensToggle<CR>
endif

if has('gui_running')
	nnoremap <silent> <F10> <Cmd>ToggleMenu<CR>
	inoremap <silent> <F10> <Cmd>ToggleMenu<CR>
	command ToggleMenu if &go=~'m'|set go-=m|else|set go+=m|endif
elseif has('nvim')
	nnoremap <silent> <F10> <Cmd>FzfLua menus<CR>
	nnoremap <silent> <F22> <Cmd>DropbarToggle<CR>
endif

nnoremap <silent> <F11> <Cmd>NvimTreeToggle<CR>
inoremap <silent> <F11> <Cmd>NvimTreeToggle<CR>
nnoremap <silent> <F23> <Cmd>NvimTreeFindFileToggle<CR>
inoremap <silent> <F23> <Cmd>NvimTreeFindFileToggle<CR>

" fzf keys {{{2
nnoremap <silent> <F12> <Cmd>FzfLua builtin<CR>
nnoremap <silent> <C-B> <Cmd>FzfLua buffers<CR>
nnoremap <silent> <C-G> <Cmd>FzfLuaTags<CR>
nnoremap <silent> <C-T> <Cmd>FzfLuaBTags<CR>
nnoremap <silent> <C-P> <Cmd>FzfLua files<CR>
nnoremap <silent> <C-Y> <Cmd>FzfLua tabs<CR>
nnoremap <silent> <C-J> <Cmd>FzfLua grep<CR>
nnoremap <silent> <C-X> <Cmd>FzfLua commands<CR>
cnoremap <silent> <C-X> <Esc><Cmd>FzfLua command_history<CR>

" free: <C-K>, <C-H>

" snippets extras {{{2
if has('nvim')
	" C-L also stops snippet session
	nnoremap <silent> <C-L> <Cmd>call v:lua.vim.snippet.stop()<Bar>call v:lua.require'snippy'.finish()<Bar>nohlsearch<Bar>diffupdate<Bar>normal! <C-L><CR>

	xmap <silent> <C-X> <Plug>(snippy-cut-text)
endif

" smart Tab completion (vim only) {{{2
if !has('nvim')
	function! LiskinTabComplete() abort
		if pumvisible()
			return "\<C-N>"
		elseif strpart(getline('.'), 0, col('.') - 1) =~ '^\s*$'
			return "\<Tab>"
		elseif &omnifunc != ''
			return "\<C-X>\<C-O>"
		else
			return "\<C-N>"
		endif
	endfunction
	function! LiskinShiftTabComplete() abort
		if pumvisible()
			return "\<C-P>"
		else
			return "\<Tab>"
		endif
	endfunction
	inoremap <silent> <Tab> <C-R>=LiskinTabComplete()<CR>
	inoremap <silent> <S-Tab> <C-R>=LiskinShiftTabComplete()<CR>
endif
" nvim - see ~/.nvim/init/plug_cmp.lua for nvim

" emulate vim's wildoptions=pum bindings in neovim {{{2
if has('nvim')
	cnoremap <expr> <Up> wildmenumode() ? "\<Left>" : "\<Up>"
	cnoremap <expr> <Down> wildmenumode() ? "\<Right>" : "\<Down>"
	cnoremap <expr> <Left> wildmenumode() ? "\<Up>" : "\<Left>"
	cnoremap <expr> <Right> wildmenumode() ? "\<Down>" : "\<Right>"

	" also make it behave slightly more like ins-completion
	set wildcharm=<C-Z>
	cnoremap <expr> <Tab> wildmenumode() ? "\<Right>" : "\<C-Z>"
	cnoremap <expr> <CR> wildmenumode() ? "\<C-Y>" : "\<CR>"

	" tweak ins-completion popup menu to behave like my cmp config
	inoremap <expr> <Tab> pumvisible() ? "\<Down>" : "\<Tab>"
	inoremap <expr> <CR> pumvisible() ? "\<C-Y>" : "\<CR>"
endif

" cloning/closing tabs {{{2
nnoremap <silent> <C-W>S <Cmd>CloneBufTmp<CR>
nnoremap <silent> <C-W>C <Cmd>tabclose<CR>

" git (fugitive) shortcuts {{{2
nnoremap <silent> <Leader>gg <Cmd>0tab G<CR>
nnoremap <silent> <Leader>gv <Cmd>Gvdiffsplit<CR>
noremap <silent> <Leader>gb <Cmd>FzfLua git_blame<CR>
noremap <silent> <Leader>gB <Cmd>FzfLua git_bcommits<CR>
nnoremap <Leader>gl :Git log --oneline --graph --decorate origin/HEAD..

" C-X is commands, remap decrement to C-Q {{{2
nnoremap <silent> <C-Q> <C-X>
vnoremap <silent> <C-Q> <C-X>

" prevent x from overriding what's in the clipboard. {{{2
nnoremap <silent> x "_x
vnoremap <silent> x "_x
nnoremap <silent> X "_X
vnoremap <silent> X "_X

" seamlessly treat visual lines as actual lines when moving around. {{{2
nnoremap <silent> j gj
nnoremap <silent> k gk
xnoremap <silent> j gj
xnoremap <silent> k gk
inoremap <silent> <expr> <Down> pumvisible() ? "\<Down>" : "\<C-\>\<C-O>gj"
inoremap <silent> <expr> <Up> pumvisible() ? "\<Up>" : "\<C-\>\<C-O>gk"

" allow switching tabs in Terminal-mode
tnoremap <silent> <C-PageUp> <C-\><C-N><C-PageUp>
tnoremap <silent> <C-PageDown> <C-\><C-N><C-PageUp>

" hop keys {{{2
if has('nvim')
	noremap <silent> s <Cmd>Hop Char1<CR>
	noremap <silent> Sw <Cmd>Hop Word<CR>
	noremap <silent> Sl <Cmd>Hop LineStart<CR>
	noremap <silent> SL <Cmd>Hop Line<CR>
	noremap <silent> St <Cmd>Hop Nodes<CR>
	noremap <silent> Sn <Cmd>Hop NodesNamed<CR>
	noremap <silent> S/ <Cmd>Hop Pattern<CR>
	noremap <silent> SS <Cmd>Hop Anywhere<CR>
	noremap <silent> S. <Cmd>Hop TextObjects<CR>
	noremap <silent> S_ <Cmd>Hop TextObjects markup.link.label<CR>

	noremap <silent> Hs <Cmd>Hop Char1MW<CR>
	noremap <silent> Hw <Cmd>Hop WordMW<CR>
	noremap <silent> Hl <Cmd>Hop LineStartMW<CR>
	noremap <silent> HL <Cmd>Hop LineMW<CR>
	noremap <silent> H/ <Cmd>Hop PatternMW<CR>
	noremap <silent> HH <Cmd>Hop AnywhereMW<CR>
endif

" copilot shortcuts {{{2
nnoremap <silent> <Leader>co <Cmd>LspCopilotToggle<CR>

" vim:set foldenable foldmethod=marker: {{{1
