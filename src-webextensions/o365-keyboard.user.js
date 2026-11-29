// ==UserScript==
// @name        O365 - tweak keyboard shortcuts
// @namespace   https://github.com/liskin/dotfiles/tree/home/src-webextensions
// @match       https://outlook.office.com/*
// @match       https://outlook.office.com.mcas.ms/*
// @match       https://outlook.cloud.microsoft/*
// @grant       none
// @version     1
// ==/UserScript==

document.addEventListener('keydown', function (e) {
	/* prevent Outlook Calendar from hijacking Alt+[0-9] */
	if (e.altKey && e.key.match(/^\d+$/)) {
		e.stopPropagation();
		e.stopImmediatePropagation();
	}

	/* prevent Outlook from showing hints when Alt is released */
	if (e.code == "AltLeft") {
		e.stopPropagation();
		e.stopImmediatePropagation();
	}
}, {capture: true});

document.addEventListener('keyup', function (e) {
	/* prevent Outlook Calendar from hijacking Alt+[0-9] */
	if (e.altKey && e.key.match(/^\d+$/)) {
		e.stopPropagation();
		e.stopImmediatePropagation();
	}

	/* prevent Outlook from showing hints when Alt is released */
	if (e.code == "AltLeft") {
		e.stopPropagation();
		e.stopImmediatePropagation();
	}
}, {capture: true});
