-- see also 'init.lazy.plug_presenting'

local presenting = require'presenting'
local follow_md_links = require'init.lib.follow_md_links'
local plug_hop_ts = require'init.lib.hop_treesitter_objects'
local fzf_lua = require'fzf-lua'

local function present_in_argv()
	return vim.tbl_contains(vim.v.argv, '-c') and vim.tbl_contains(vim.v.argv, 'Present')
end

if present_in_argv() then
	vim.g.lsp_disabled = 1
end

local function resize_slide_window(win)
	local c = vim.api.nvim_win_get_config(win)
	vim.api.nvim_win_set_config(win, {
		relative = 'editor',
		row = 1,
		col = c.col,
		height = vim.o.lines - 3,
	})
end

local presenting_configure_slide_buffer = presenting.config.configure_slide_buffer
local function configure_slide_buffer(buf, win)
	presenting_configure_slide_buffer(buf, win)

	if vim.fn.has("nvim-0.13") == 1 then
		vim.wo[win].showbreak = 'NONE'
	else
		vim.wo[win].wrap = false
	end
	vim.wo[win].conceallevel = 2
	vim.wo[win].concealcursor = 'nvc'
	vim.wo[win].cursorline = true
	vim.wo[win].winhighlight = table.concat({
		'NormalFloat:Normal',
		'@markup.link:UnderlinedAlso',
		'@markup.raw.block:PresentingMarkupRawBlock',
	}, ',')

	-- breakindent for quotes as well
	vim.bo[buf].formatlistpat = vim.bo[buf].formatlistpat:gsub("%[%-%*%+%]", "[-*+>]")

	vim.w[win].airline_disable_statusline = 1

	-- conceal ZWNJ (we need before ^# in code listings)
	vim.api.nvim_buf_call(buf, function()
		vim.cmd.syntax('match ZeroWidthNonJoiner "[\\u200b]" conceal')
	end)

	resize_slide_window(win)
end

local function slide_change_hook(_cur, _old)
	-- cursor to the top
	vim.api.nvim_win_set_cursor(Presenting._state.slide_win, {1, 0})

	-- enable Limelight for slides containing `<!-- presenting: limelight -->`
	local lines = vim.api.nvim_buf_get_lines(Presenting._state.slide_buf, 0, -1, false)
	if vim.tbl_contains(lines, '<!-- presenting: limelight -->') then
		vim.cmd('Limelight')
	else
		vim.cmd('Limelight!')
	end
end

local restore_opts

local function quit()
	if restore_opts then
		restore_opts()
		restore_opts = nil
	end

	if present_in_argv() then
		vim.cmd.qa()
	else
		presenting.quit()
	end
end

local Nav = {}

function Nav.cur()
	return presenting._state.slide
end

function Nav.max()
	return Presenting._state.n_slides
end

function Nav.jump(n)
	local old = Nav.cur()
	n = math.max(1, math.min(n, Nav.max()))
	if n == 1 then
		presenting.first()
	else
		presenting._state.slide = n - 1
		presenting.next()
	end
	slide_change_hook(n, old)
end

function Nav.first()
	Nav.jump(1)
end

function Nav.last()
	Nav.jump(Nav.max())
end

function Nav.next()
	Nav.jump(Nav.cur() + 1)
end

function Nav.prev()
	Nav.jump(Nav.cur() - 1)
end

local function select_slide()
	vim.ui.select(presenting._state.slides, {
		prompt = 'Select slide:',
		format_item = function(slide)
			local heading = vim.split(slide, '\n')[1]
			local indented = heading:gsub("^(#+) ", function(hashes)
				return string.rep("  ", #hashes - 1)
			end)
			return indented
		end,
		preview_item = function(slide)
			local buf = vim.api.nvim_create_buf(false, true)
			local lines = vim.split(slide, '\n', { plain = true, trimempty = true })
			vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
			vim.bo[buf].bufhidden = 'wipe'
			vim.bo[buf].filetype = 'markdown'
			return { buf = buf }
		end,
		kind = "presenting.nvim",
		__locate_pos = presenting._state.slide,
	}, function(_, n)
		if n then
			Nav.jump(n)
		end
	end)
end

local function jump_paragraph(direction)
	vim.cmd("normal! " .. (direction > 0 and '}' or '{'))

	-- move to the first non-empty line of the paragraph
	while vim.fn.getline('.') == '' and vim.fn.line('.') > 1 and vim.fn.line('.') < vim.fn.line('$') do
		vim.cmd("normal! " .. (direction > 0 and 'j' or 'k'))
	end
end

local function reload()
	local cur = Nav.cur()
	presenting.quit()
	vim.cmd.Presenting()
	vim.schedule(function()
		Nav.jump(cur)
	end)
end

presenting.setup {
	options = {
		width = math.min(80, math.floor(vim.o.columns * 0.8)),
	},
	keymaps = {
		['f'] = {},
		['l'] = {},
		['n'] = {},
		['p'] = {},
		['q'] = quit,
		['R'] = reload,
		['<Home>'] = Nav.first,
		['<End>'] = Nav.last,
		['<PageUp>'] = Nav.prev,
		['<PageDown>'] = Nav.next,
		['<CR>'] = follow_md_links.follow_link,
		['<Tab>'] = function()
			plug_hop_ts.text_objects({'markup.link.label', 'markup.link.url'})
		end,
		['<C-T>'] = select_slide,
		['<Leader>zz'] = function() vim.cmd('Limelight!!') end,
		['{'] = function() jump_paragraph(-1) end,
		['}'] = function() jump_paragraph(1) end,
		['<Space>'] = function() jump_paragraph(1) end,
	},
	configure_slide_buffer = configure_slide_buffer,
}

presenting.resize = (function(orig)
	return function()
		orig()
		local s = Presenting._state
		if s and s.slide_win and vim.api.nvim_win_is_valid(s.slide_win) then
			resize_slide_window(s.slide_win)
		end
	end
end)(presenting.resize)

vim.api.nvim_create_user_command('Present', function()
	do
		local guicursor = vim.o.guicursor
		local cmdheight = vim.o.cmdheight
		local winborder = vim.o.winborder
		local limelight_conceal_ctermfg = vim.g.limelight_conceal_ctermfg
		local limelight_bop = vim.g.limelight_bop
		local fzf_backdrop = vim.tbl_get(fzf_lua.config.setup_opts, 'winopts', 'backdrop')
		if fzf_backdrop == nil then
			fzf_backdrop = vim.tbl_get(fzf_lua.config.defaults, 'winopts', 'backdrop')
		end

		restore_opts = function()
			vim.o.guicursor = guicursor
			vim.o.cmdheight = cmdheight
			vim.o.winborder = winborder

			vim.g.limelight_conceal_ctermfg = limelight_conceal_ctermfg
			vim.cmd.colorscheme(vim.g.colors_name)

			vim.g.limelight_bop = limelight_bop

			fzf_lua.setup { winopts = { backdrop = fzf_backdrop } }

			vim.cmd.DoMatchParen()
		end

		vim.o.guicursor = 'a:hor1'
		vim.o.cmdheight = 0
		vim.o.winborder = ''

		vim.g.limelight_conceal_ctermfg = 233
		vim.cmd.colorscheme(vim.g.colors_name)

		vim.g.limelight_bop = '\\%^'

		fzf_lua.setup { winopts = { backdrop = 0 } }

		vim.cmd.NoMatchParen()
	end

	if present_in_argv() then
		vim.cmd.cd(vim.fn.expand('%:p:h'))

		vim.keymap.set('n', 'gx', follow_md_links.follow_link)
	end

	presenting.config.options.footer_text = vim.fn.expand('%:t')
	vim.cmd.Presenting()
	vim.schedule(function()
		slide_change_hook(presenting._state.slide, nil)
	end)
end, {})
