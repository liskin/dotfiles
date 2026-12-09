#Requires AutoHotkey v2.0

IsNormalWindow(WinTitle?) {
	w := WinExist(WinTitle?)
	if !w
		return false

	; Skip windows with no title.
	if !WinGetTitle(w)
		return false

	; Exclude common system and desktop classes.
	switch WinGetClass(w) {
		case "Progman", "WorkerW", "Shell_TrayWnd", "Shell_SecondaryTrayWnd":
			return false
	}

	; Skip minimised windows.
	if WinGetMinMax(w) = -1
		return false

	; Skip ToolWindows unless they have an AppWindow style.
	exStyle := WinGetExStyle(w)
	if (exStyle & 0x80 && !(exStyle & 0x40000))
		return false

	; Skip any window that is owned by another (filters out context menus, dropdowns, tooltips, and dialogs).
	if (DllCall("GetWindow", "Ptr", w, "UInt", 4, "Ptr")) ; GW_OWNER = 4
		return false

	; Skip invisible windows.
	if (!DllCall("IsWindowVisible", "Ptr", w))
		return false

	return true
}

WinGetListNormal(Monitor?) {
	if IsSet(Monitor)
		MonitorGetWorkArea(Monitor, &L, &T, &R, &B)

	res := []
	for w in WinGetList() {
		if !IsNormalWindow(w)
			continue

		if IsSet(Monitor) {
			WinGetPos(&wX, &wY, &wW, &wH, w)
			winCenterX := wX + (wW / 2)
			winCenterY := wY + (wH / 2)
			if !(winCenterX >= L && winCenterX < R && winCenterY >= T && winCenterY < B)
				continue
		}

		res.Push(w)
	}
	return res
}

;DbgWinGetListNormal() {
;	s := ""
;	for w in WinGetListNormal() {
;		t := WinGetTitle(w)
;		s .= w " (" t ")`n"
;	}
;
;	MsgBox "Windows:`n" s
;}

WinActivateMouse(WinTitle?) {
	if !(w := WinExist(WinTitle?))
		return

	WithWinDelay(-1, WinActivate, w)

	WinGetPos(&X, &Y, &W, &H, w)
	WithCoordMode("Mouse", "Screen", MouseGetPos, &mX, &mY)
	if !(mX >= X && mX < (X + W) && mY >= Y && mY < (Y + H))
		WithCoordMode("Mouse", "Screen", MouseMove, X + W / 2, Y + H / 2, 0)
}

GetMonitorByPos(X, Y, WorkArea?) {
	loop {
		try {
			if WorkArea ?? false
				MonitorGetWorkArea(A_Index, &L, &T, &R, &B)
			else
				MonitorGet(A_Index, &L, &T, &R, &B)
			if X >= L && X < R && Y >= T && Y < B
				return A_Index
		} catch {
			return
		}
	}
}

GetMonitorByMouse(WorkArea?) {
	WithCoordMode("Mouse", "Screen", MouseGetPos, &mouseX, &mouseY)
	return GetMonitorByPos(mouseX, mouseY, WorkArea?)
}

GetMonitorByActive(WorkArea?) {
	if !WinExist("A")
		return

	WinGetPos(&wX, &wY, &wW, &wH)
	winCenterX := wX + (wW / 2)
	winCenterY := wY + (wH / 2)

	return GetMonitorByPos(winCenterX, winCenterY, WorkArea?)
}

; Cycle focus to the next monitor.
CycleMonitors(Direction := 1) {
	_SwitchMonitor(Direction)
}

FocusMonitor(Index) {
	_SwitchMonitor(, Index)
}

_SwitchMonitor(Direction?, Index?) {
	monitors := GetMonitorsRowMajor()
	if !monitor := _ByDirectionOrIndex(() => GetMonitorByMouse(true), monitors, Direction?, Index?)
		return

	; Bring the current window to the front.
	; (Otherwise we wouldn't return back to it.)
	WinMoveTop("A")

	; Activate first window on the target monitor.
	for w in WinGetListNormal(monitor) {
		return WinActivateMouse(w)
	}

	; Fallback: center mouse on the target monitor.
	MonitorGetWorkArea(monitor, &L, &T, &R, &B)
	WithCoordMode("Mouse", "Screen", MouseMove, L + (R - L) / 2, T + (B - T) /2)
}

; Cycle focus to the next window
CycleWindows(Direction := 1) {
	_SwitchWindow(Direction)
}

FocusWindow(Index) {
	_SwitchWindow(, Index)
}

_SwitchWindow(Direction?, Index?) {
	if !monitor := GetMonitorByActive(true)
		return

	wins := WinGetListNormal(monitor)
	pos := GetPosMap(wins)
	wins := SortWinsColumnMajor(wins, pos)
	wins := FilterOutObscuredWins(wins, pos)

	if win := _ByDirectionOrIndex(() => WinExist("A"), wins, Direction?, Index?)
		WinActivateMouse(win)
}

SwapWindowUpDown(Direction := 1) {
	_SwapWindow(Direction, , true)
}

SwapWindowWith(Index) {
	_SwapWindow(, Index)
}

SwapMaster() {
	if !monitor := GetMonitorByActive(true)
		return

	wins := WinGetListNormal(monitor)
	pos := GetPosMap(wins)
	wins := SortWinsColumnMajor(wins, pos)
	wins := FilterOutObscuredWins(wins, pos)

	win1 := WinExist("A")
	win2 := FindMasterWindow(wins, pos)
	if !win1 || !win2 || win1 = win2
		return

	WithWinDelay(-1, WinMove, pos[win1].x, pos[win1].y, pos[win1].w, pos[win1].h, win2)
	WithWinDelay(-1, WinMove, pos[win2].x, pos[win2].y, pos[win2].w, pos[win2].h, win1)
	WinActivateMouse(win1)
}

_SwapWindow(Direction?, Index?, ActivateOld?) {
	if !monitor := GetMonitorByActive(true)
		return

	wins := WinGetListNormal(monitor)
	pos := GetPosMap(wins)
	wins := SortWinsColumnMajor(wins, pos)
	wins := FilterOutObscuredWins(wins, pos)

	win1 := WinExist("A")
	win2 := _ByDirectionOrIndex(win1, wins, Direction?, Index?)
	if !win1 || !win2 || win1 = win2
		return

	WithWinDelay(-1, WinMove, pos[win1].x, pos[win1].y, pos[win1].w, pos[win1].h, win2)
	WithWinDelay(-1, WinMove, pos[win2].x, pos[win2].y, pos[win2].w, pos[win2].h, win1)
	if ActivateOld ?? false
		WinActivateMouse(win1)
	else
		WinActivateMouse(win2)
}

_ByDirectionOrIndex(GetCur, L, Direction?, Index?) {
	if IsSet(Index) {
		try {
			return L[Index]
		} catch IndexError {
			return
		}
	} else if IsSet(Direction) {
		if !cur := HasMethod(GetCur) ? GetCur() : GetCur
			return

		for i, x in L {
			if x = cur {
				return L[Mod(L.Length + i - 1 + Direction, L.Length) + 1]
			}
		}
	} else {
		throw Error("_ByDirectionOrIndex: neither Direction nor Index")
	}
}

SortWinsColumnMajor(Wins, Pos?) {
	if !IsSet(Pos)
		Pos := GetPosMap(Wins)

	; TODO: tolerance?
	InsertionSort(Wins, (a, b) => Pos[a].x = Pos[b].x ? Pos[a].y < Pos[b].y : Pos[a].x < Pos[b].x)
	return Wins
}

FilterOutObscuredWins(Wins, Pos?) {
	if !IsSet(Pos)
		Pos := GetPosMap(Wins)

	visible := []
	for win in Wins {
		winRect := Pos[win]

		obscured := false
		for v in visible {
			vRect := Pos[v]
			if (vRect.x <= winRect.x && vRect.y <= winRect.y
			&& (vRect.x + vRect.w) >= (winRect.x + winRect.w)
			&& (vRect.y + vRect.h) >= (winRect.y + winRect.h)) {
				obscured := true
				break
			}
		}
		if !obscured
			visible.Push(win)
	}
	return visible
}

FindMasterWindow(Wins, Pos?) {
	if !IsSet(Pos)
		Pos := GetPosMap(Wins)

	master := false
	masterSize := 0
	for win in Wins {
		winRect := Pos[win]
		winSize := winRect.w ** 2 + winRect.h ** 2
		if winSize > masterSize {
			masterSize := winSize
			master := win
		}
	}

	return master
}

GetMonitorsRowMajor(Pos?) {
	if !IsSet(Pos)
		Pos := GetMonitorPosMap()

	mons := []
	for i, _ in Pos {
		mons.Push(i)
	}

	InsertionSort(mons, (a, b) => Pos[a].t = Pos[b].t ? Pos[a].l < Pos[b].l : Pos[a].t < Pos[b].t)
	return mons
}

GetPosMap(wins) {
	pos := Map()
	for win in wins {
		WinGetPos(&X, &Y, &W, &H, win)
		pos[win] := {x: X, y: Y, w: W, h: H}
	}
	return pos
}

GetMonitorPosMap(WorkArea?) {
	pos := Map()
	loop {
		try {
			if WorkArea ?? false
				MonitorGetWorkArea(A_Index, &L, &T, &R, &B)
			else
				MonitorGet(A_Index, &L, &T, &R, &B)
			pos[A_Index] := {l: L, t: T, r: R, b: B}
		} catch {
			return pos
		}
	}
}

; TODO: move elsewhere
InsertionSort(A, LessThan := (a,b) => a < b) {
	i := 1
	while (i < A.Length) {
		x := A[i + 1]
		j := i
		while (j > 0 && LessThan(x, A[j])) {
			A[j + 1] := A[j]
			j -= 1
		}
		A[j + 1] := x
		i += 1
	}
	return A
}

WinMoveToCentre(WinTitle, Monitor, fW, fH) {
	if !(w := WinExist(WinTitle?))
		return

	MonitorGet(monitor, &mL, &mT, &mR, &mB)
	mW := mR - mL
	mH := mB - mT

	wW := Round(mW * fW)
	wH := Round(mH * fH)
	wX := mL + Round((mW - wW) / 2)
	wY := mT + Round((mH - wH) / 2)
	WithWinDelay(-1, WinMove, wX, wY, wW, wH, w)
	WinActivateMouse(w)
}

RunMoveToCentre(Target, fW := 0.5, fH := 0.5, ExpectedProcessName?) {
	monitor := GetMonitorByMouse()
	w := WinExist("A")

	Run(Target)

	if monitor && w && WinWaitNotActive(w, , 5) {
		sleep 100 ; wait for the window to appear
		w := WinExist("A")
		if !IsSet(ExpectedProcessName) || WinGetProcessName(w) == ExpectedProcessName {
			sleep 100 ; let FancyZones move the window first
			WinMoveToCentre(w, monitor, fW, fH)
		}
	}
}
