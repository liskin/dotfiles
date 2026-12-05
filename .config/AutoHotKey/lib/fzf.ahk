#Requires AutoHotkey v2.0

#Include "win.ahk"
#Include "with.ahk"

class Fzf {
	static shell := ComObject("WScript.Shell")

	static Pick(Options) {
		monitor := GetMonitorByMouse()
		if monitor
			MonitorGet(monitor, &mL, &mT, &mR, &mB)

		fzf := this.shell.Exec(EnvGet("USERPROFILE") . "\bin\fzf.exe")
		for opt in Options {
			fzf.StdIn.WriteLine(opt)
		}
		fzf.StdIn.Close()

		if WinWait("\bin\fzf.exe", , 5) {
			sleep 100 ; let FancyZones move the window first

			monitorWidth := mR - mL
			monitorHeight := mB - mT
			windowWidth := Round(monitorWidth * 0.3)
			windowHeight := Round(monitorHeight * 0.5)
			windowX := mL + Round((monitorWidth - windowWidth) / 2)
			windowY := mT + Round((monitorHeight - windowHeight) / 2)
			WinMove windowX, windowY, windowWidth, windowHeight
			WinActivateMouse()
		}

		return fzf.StdOut.ReadLine()
	}
}
