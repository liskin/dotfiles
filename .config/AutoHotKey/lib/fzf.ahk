#Requires AutoHotkey v2.0

#Include "win.ahk"
#Include "with.ahk"

class Fzf {
	static shell := ComObject("WScript.Shell")

	static Pick(Options, fW := 0.3, fH := 0.3) {
		monitor := GetMonitorByMouse()

		fzf := this.shell.Exec(EnvGet("USERPROFILE") . "\bin\fzf.exe")
		for opt in Options {
			fzf.StdIn.WriteLine(opt)
		}
		fzf.StdIn.Close()

		if monitor && (w := WinWait("\bin\fzf.exe", , 5)) {
			sleep 100 ; let FancyZones move the window first
			WinMoveToCentre(w, monitor, fW, fH)
		}

		return fzf.StdOut.ReadLine()
	}
}
