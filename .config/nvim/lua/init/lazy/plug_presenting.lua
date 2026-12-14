return {
	'presenting.nvim',
	cmd = {
		'Present',
	},
	before = function()
		require('lz.n').trigger_load('hop.nvim')
		require('lz.n').trigger_load('fzf-lua')
	end,
	after = function()
		require 'init.plug_presenting'
	end,
}
