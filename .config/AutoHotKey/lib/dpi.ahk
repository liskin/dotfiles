#Requires AutoHotkey v2.0

; fix DPI scaling issues (mouse/window pos/size)
DllCall("SetThreadDpiAwarenessContext", "ptr", -4, "ptr")
