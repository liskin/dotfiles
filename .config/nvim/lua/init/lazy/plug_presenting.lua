return {
	'presenting.nvim',
	cmd = {
		'Present',
	},
	before = function()
		require('lz.n').trigger_load('hop.nvim')
	end,
	after = function()
		require 'init.plug_presenting'
	end,
}
