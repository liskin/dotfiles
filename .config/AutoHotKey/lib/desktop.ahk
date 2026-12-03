#Requires AutoHotkey v2.0

VD.CreateUntil(12)

MoveToDesktopNum(N) {
	w := WinExist("A")
	if !w
		return

	; less flicker than VD.MoveWindowToDesktopNum(…).follow()
	VD.GoToDesktopNum(N, false)
	VD.MoveWindowToCurrentDesktop(w)
	WinMoveTop(w)
}

PreviousDesktopNum := 1
VD.RegisterDesktopNotifications()
VD.DefineProp("CurrentVirtualDesktopChanged", {Call:CurrentVirtualDesktopChanged})
CurrentVirtualDesktopChanged(OldNum, NewNum) {
	global PreviousDesktopNum := OldNum
}

GoToPreviousDesktop() {
	VD.GoToDesktopNum(PreviousDesktopNum, false)
}

OnMessage(0x007E, OnMonitorsChange) ; WM_DISPLAYCHANGE
OnMonitorsChange(wParam, lParam, msg, hwnd) {
	SetTimer(HandleMonitorsChange, -500) ; debounce
}

HandleMonitorsChange() {
	count := MonitorGetCount()
	pin := count != 1

	for w in WithDetectHiddenWindows(WinGetList, "ahk_group AutoPin") {
		if !IsNormalWindow(w)
			continue

		if pin {
			VD.PinWindow(w)
		} else {
			VD.UnPinWindow(w)
			VD.MoveWindowToDesktopNum(w, 1)
		}
	}
}
