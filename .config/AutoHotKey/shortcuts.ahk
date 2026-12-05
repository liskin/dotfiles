#Requires AutoHotkey v2.0

; Win+Space - PowerToys FancyZones editor (layout switcher)
#Space::Run(A_ScriptDir . "\bin\layout-switch.ahk")
+#Space::Send "+#``"

; Win+M - minimise active
; Shift+Win+M - minimise all
#m::WinMinimize "A"
; TODO: bind minimise to something else - Win+M in xmonad is mirror layout

; Win+W - maximise toggle
#w:: {
	if WinExist("A") {
		if WinGetMinMax() = 1
			WithWinDelay(-1, WinRestore)
		else
			WithWinDelay(-1, WinMaximize)
		WinActivateMouse
	}
}
; TODO: Win+Shift+W - maximise; Win+W - toggle full layout in FancyZones?

; Win+Esc - close window
#Esc::WinClose "A"

; Win+Tab - cycle focus to next monitor
#Tab::CycleMonitors()
; TODO: Shift+Win+Tab - swap monitors (send shortcut to FancyZones? it's super slow though)

; Win+a/s/d - focus specific monitor
#a::FocusMonitor(1)
#s::FocusMonitor(2)
#d::FocusMonitor(3)

; Win+J/K - next/prev window on current screen
#j::CycleWindows(1)
#k::CycleWindows(-1)

; Shift+Win+J/K - swap with next/prev window on current screen (keep focus - move current)
+#j::SwapWindowUpDown(1)
+#k::SwapWindowUpDown(-1)

; Win+Enter - swap with the master (biggest) window
#Enter::SwapMaster()

; Win+1/2/3/... - focus window on current screen
#1::FocusWindow(1)
#2::FocusWindow(2)
#3::FocusWindow(3)
#4::FocusWindow(4)
#5::FocusWindow(5)
#6::FocusWindow(6)
#7::FocusWindow(7)
#8::FocusWindow(8)
#9::FocusWindow(9)
#0::FocusWindow(10)

; Shift+Win+1/2/3/... - swap window with another on current screen (focus new - switch to target)
+#1::SwapWindowWith(1)
+#2::SwapWindowWith(2)
+#3::SwapWindowWith(3)
+#4::SwapWindowWith(4)
+#5::SwapWindowWith(5)
+#6::SwapWindowWith(6)
+#7::SwapWindowWith(7)
+#8::SwapWindowWith(8)
+#9::SwapWindowWith(9)
+#0::SwapWindowWith(10)

; Alt+F1/F2/F3/… - workspace 1, 2, 3, …
!F1::VD.GoToDesktopNum(1, false)
!F2::VD.GoToDesktopNum(2, false)
!F3::VD.GoToDesktopNum(3, false)
!F4::VD.GoToDesktopNum(4, false)
!F5::VD.GoToDesktopNum(5, false)
!F6::VD.GoToDesktopNum(6, false)
!F7::VD.GoToDesktopNum(7, false)
!F8::VD.GoToDesktopNum(8, false)
!F9::VD.GoToDesktopNum(9, false)
!F10::VD.GoToDesktopNum(10, false)
!F11::VD.GoToDesktopNum(11, false)
!F12::VD.GoToDesktopNum(12, false)

; Ctrl+F1/F2/F3/… - move window to workspace 1, 2, 3, …
^F1::MoveToDesktopNum(1)
^F2::MoveToDesktopNum(2)
^F3::MoveToDesktopNum(3)
^F4::MoveToDesktopNum(4)
^F5::MoveToDesktopNum(5)
^F6::MoveToDesktopNum(6)
^F7::MoveToDesktopNum(7)
^F8::MoveToDesktopNum(8)
^F9::MoveToDesktopNum(9)
^F10::MoveToDesktopNum(10)
^F11::MoveToDesktopNum(11)
^F12::MoveToDesktopNum(12)

; Win+N - previous workspace
#n::GoToPreviousDesktop()

; Win+L - can't remap? :-(
; Win+; - lock screen
#;::DllCall("LockWorkStation")

; Shift+Win+Arrows - FancyZones moves
+#Left:: {
	if WinExist("A") {
		Send "#{Left}"
		WinActivateMouse
	}
}
+#Right:: {
	if WinExist("A") {
		Send "#{Right}"
		WinActivateMouse
	}
}
+#Up:: {
	if WinExist("A") {
		Send "#{Up}"
		WinActivateMouse
	}
}
+#Down:: {
	if WinExist("A") {
		Send "#{Down}"
		WinActivateMouse
	}
}

; Win+Arrows - media keys
#Left::Send "{Media_Prev}"
#Right::Send "{Media_Next}"
#Up::Send "{Media_Stop}"
#Down::Send "{Media_Play_Pause}"

; Shift+End - Shift-Insert to compensate for X13's reduced keyboard
#HotIf WinActive("ahk_group Terminals")
+End::Send "+{Insert}"
#HotIf

; Ctrl+Win+a/s/d/n/m - alternative shortcuts for the original Windows shortcuts
^#a::Send "#a" ; action center
^#s::Send "#s" ; start menu search
^#d::Send "#d" ; display/hide desktop
^#n::Send "#n" ; notifications & calendar
^#m::Send "#m" ; minimise all
