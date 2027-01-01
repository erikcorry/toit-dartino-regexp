# toit-dartino-regexp

This is a work-in-progress port of the Dartino regexps (JavaScript
compatible) to Toit.

It is reasonably compatible with ES5 regexps, but very slow.

Apart from the JavaScript syntax there are constructors for the syntax of
other tools: `RegExp.vim`, `RegExp.ed`, and `RegExp.sed` (GNU sed without `-E`).
Like sed itself, `RegExp.sed` finds the longest of the leftmost matches.

To replace matches, use `replace`, which calls a block for each match:

```
re := RegExp "(\\w+)@(\\w+)"
re.replace --all "a@b c@d": | match | "$match[2] at $match[1]"  // => "b at a d at c"
```

To search a lot of text, `find-required-substring` gives you a string that is in
every match.  Parts of the text that don't contain it can be skipped, which is
much faster than running the regexp on them.  The code for this is only included
in programs that use it.

```
re := RegExp "[a-z]+-foo[0-9]*"
re.find-required-substring  // => "-foo"
```
