# toit-dartino-regexp

This is a work-in-progress port of the Dartino regexps (JavaScript
compatible) to Toit.

It is reasonably compatible with ES5 regexps, but very slow.

Apart from the JavaScript syntax there are constructors for the syntax of
other tools: `RegExp.vim`, `RegExp.ed`, and `RegExp.sed` (GNU sed without `-E`).
Like sed itself, `RegExp.sed` finds the longest of the leftmost matches.
