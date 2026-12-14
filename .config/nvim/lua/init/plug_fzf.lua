-- see also 'init.lazy.plug_fzf'

local fzf_lua = require'fzf-lua'
local fzf_lua_actions = require'fzf-lua.actions'
local lib_lsp = require'init.lib.lsp'

fzf_lua.setup {
	'fzf-native',
	fzf_colors = true,

	winopts = {
		---@diagnostic disable-next-line: missing-fields
		preview = {
			flip_columns = 160,
			horizontal = "right:50%,border-left",
			vertical = "down:45%,border-top",
		},

		width = 1,
		height = 0.80,
		row = 1,

		treesitter = {
			-- too buggy (and slow) with fzf-native's preview
			enabled = false,
		},
	},

	defaults = {
		file_icons = false,
		no_hide = true,
	},

	files = {
		hidden = true,
		follow = true,
		fd_opts = '--no-require-git --no-ignore-parent ' .. fzf_lua.config.defaults.files.fd_opts,
	},

	grep = {
		hidden = true,
		follow = true,
		rg_opts = '--glob=!.git --no-require-git --no-ignore-parent ' .. fzf_lua.config.defaults.grep.rg_opts,
	},

	lsp = {
		symbols = {
			symbol_style = 3,
			parent_postfix = ".",
		},
	},

	commands = {
		actions = {
			["ctrl-x"] = fzf_lua_actions.ex_run_cr,
		},
	},

	command_history = {
		actions     = {
			["enter"] = fzf_lua_actions.ex_run,
			["ctrl-x"] = fzf_lua_actions.ex_run_cr,
			["ctrl-d"] = { fn = fzf_lua_actions.ex_del, field_index = "{+n}", reload = true },
			["ctrl-e"] = false,
		},
	},

	ui_select = function(ui_opts, _items)
		if ui_opts.kind == "presenting.nvim" and ui_opts.__locate_pos then
			return {
				locate = true,
				__locate_pos = ui_opts.__locate_pos,
			}
		end

		return {}
	end,
}

vim.keymap.set('n', 'gX', fzf_lua.lsp_finder, { desc = "fzf lsp_finder" })

local function treesitter_available()
	local bufnr = vim.api.nvim_get_current_buf()
	if not vim.treesitter.highlighter.active[bufnr] then
		return false
	end

	local parser_name = vim.treesitter.language.get_lang(vim.bo[bufnr].filetype)
	if not parser_name then
		return false
	end

	return not vim.tbl_isempty(vim.treesitter.query.get_files(parser_name, "locals"))
end

local function outline_available()
	local gO = vim.fn.maparg("gO", "n")
	if gO:find("/ftplugin/", nil, true) or gO:find(".show_toc(", nil, true) then
		return true
	elseif not gO:find("/defaults:") then
		print("[FzfLuaBTags] Unexpected gO mapping: ", gO)
	end
	return false
end

local function outline()
	vim.cmd.normal("gO")

	-- if this opened a loclist window, open it in fzf instead
	if vim.fn.getloclist(0, { winid = 0 }) ~= 0 then
		vim.cmd.lclose()
		fzf_lua.loclist({
			fzf_opts = {
				-- hide file names, lines and columns to preserve meaningful indentation
				["--with-nth"] = "5..",
			},
		})
	end
end

vim.api.nvim_create_user_command("FzfLuaBTags", function()
	if outline_available() then
		return outline()
	elseif lib_lsp.any_supports_method(vim.lsp.protocol.Methods.textDocument_documentSymbol) then
		return fzf_lua.lsp_document_symbols()
	elseif treesitter_available() then
		return fzf_lua.treesitter()
	else
		return fzf_lua.btags()
	end
end, {
	desc = "Smart FzfLua btags - gO (outline), LSP, treesitter, buffer ctags fallback"
})

vim.api.nvim_create_user_command("FzfLuaTags", function()
	if lib_lsp.any_supports_method(vim.lsp.protocol.Methods.workspace_symbol) then
		return fzf_lua.lsp_live_workspace_symbols()
	else
		return fzf_lua.tags()
	end
end, {
	desc = "Smart FzfLua tags - LSP, ctags fallback"
})
