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
