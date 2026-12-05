#Requires AutoHotkey v2.0
#SingleInstance Force

; fix DPI scaling issues (mouse/window pos/size)
#Include "../lib/dpi.ahk"

; lib
#Include "../lib/fzf.ahk"

layouts := Map(
	"tiled", 1,
	"tiled-focus", 2,
	"grid", 3,
	"grid-focus", 4,
)

names := []
for l in layouts
	names.Push(l)

selected := Fzf.Pick(names)
if selected
	Send("^!#" . layouts[selected])
