#Requires AutoHotkey v2.0
#SingleInstance Force

; fix DPI scaling issues (mouse/window pos/size)
#Include "../lib/dpi.ahk"

; lib
#Include "../lib/fzf.ahk"

layouts := [
	"tiled",
	"tiled-focus",
	"grid",
	"grid-focus",
]

switch Fzf.Pick(layouts) {
	case "tiled": Send "^!#1"
	case "tiled-focus": Send "^!#2"
	case "grid": Send "^!#3"
	case "grid-focus": Send "^!#4"
}
