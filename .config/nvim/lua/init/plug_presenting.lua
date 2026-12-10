-- see also 'init.lazy.plug_presenting'

local presenting = require'presenting'
local lspconfig = require'lspconfig'
local follow_md_links = require'init.lib.follow_md_links'
local plug_hop_ts = require'init.lib.hop_treesitter_objects'

local function present_in_argv()
	return vim.tbl_contains(vim.v.argv, '-c') and vim.tbl_contains(vim.v.argv, 'Present')
end

if present_in_argv() then
	vim.g.lsp_disabled = 1
end

local restore_opts

vim.api.nvim_create_user_command('Present', function()
	do
		local guicursor = vim.o.guicursor
		local cmdheight = vim.o.cmdheight
		local winborder = vim.o.winborder
		local limelight_conceal_ctermfg = vim.g.limelight_conceal_ctermfg

		restore_opts = function()
			vim.o.guicursor = guicursor
			vim.o.cmdheight = cmdheight
			vim.o.winborder = winborder

			vim.g.limelight_conceal_ctermfg = limelight_conceal_ctermfg
			vim.cmd.colorscheme(vim.g.colors_name)
		end

		vim.o.guicursor = 'a:hor1'
		vim.o.cmdheight = 0
		vim.o.winborder = ''

		vim.g.limelight_conceal_ctermfg = 235
		vim.cmd.colorscheme(vim.g.colors_name)
	end

	if present_in_argv() then
		vim.cmd.cd(vim.fn.expand('%:p:h'))

		vim.keymap.set('n', 'gx', follow_md_links.follow_link)
	end

	presenting.config.options.footer_text = vim.fn.expand('%:t')
	vim.cmd.Presenting()
end, {})

local function resize_slide_window(win)
	local c = vim.api.nvim_win_get_config(win)
	vim.api.nvim_win_set_config(win, {
		relative = 'editor',
		row = 2,
		col = c.col,
	})
end

local presenting_configure_slide_buffer = presenting.config.configure_slide_buffer
local function configure_slide_buffer(buf, win)
	presenting_configure_slide_buffer(buf, win)

	vim.wo[win].wrap = false
	vim.wo[win].conceallevel = 2
	vim.wo[win].concealcursor = 'n'
	vim.wo[win].cursorline = true
	vim.wo[win].winhighlight = table.concat({
		'NormalFloat:Normal',
		'@markup.link:UnderlinedAlso',
		'@markup.raw.block:PresentingMarkupRawBlock',
	}, ',')

	vim.w[win].airline_disable_statusline = 1

	resize_slide_window(win)
end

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

local function jump(n)
	if n == 1 then
		presenting.first()
	else
		presenting._state.slide = n - 1
		presenting.next()
	end
end

local function select_slide()
	vim.ui.select(presenting._state.slides, {
		prompt = 'Select slide:',
		format_item = function(slide)
			return vim.split(slide, '\n')[1]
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
			jump(n)
		end
	end)
end

presenting.setup {
	options = {
		width = 80,
	},
	keymaps = {
		['f'] = {},
		['l'] = {},
		['n'] = {},
		['p'] = {},
		['q'] = quit,
		['<Home>'] = presenting.first,
		['<End>'] = presenting.last,
		['<PageUp>'] = presenting.prev,
		['<PageDown>'] = presenting.next,
		['<CR>'] = follow_md_links.follow_link,
		['<Tab>'] = function()
			plug_hop_ts.text_objects({'markup.link.label', 'markup.link.url'})
		end,
		['<C-T>'] = select_slide,
		['<Leader>zz'] = function() vim.cmd('Limelight!!') end,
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
