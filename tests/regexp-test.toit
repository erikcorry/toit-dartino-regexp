// Copyright (c) 2015, the Dartino project authors. Please see the AUTHORS file
// for details. All rights reserved. Use of this source code is governed by a
// BSD-style license that can be found in the LICENSE.md file.

import expect show *
import regexp show RegExp
import regexp

main:
  foo-bar
  simple
  newline
  utf
  case
  char-class
  greedy
  look-around
  match
  equal-sign-after-quantifier
  non-greedy
  empty-matches
  no-match
  line-separators
  case-insensitive-utf-8
  look-ahead-captures
  vim:           RegExp.vim it
  vim --ed-mode: RegExp.ed it
  sed
  sed-errors
  replace
  required-substring

foo-bar -> none:
  re := RegExp "foo.*bar"
  expect (re.has-matching "foo bar")
  expect (re.has-matching "foobar")
  expect-not (re.has-matching "fooba")

simple -> none:
  TESTS := {
      "foo.*bar": [true,  // case sensitive.
                   false,  // multiline.
                   ["foo bar", "foobar", "foo.....bar", "foo æ bar", "xx foo xx bar xx"],
                   ["fooba", "fobar", "foo baR", "f oobar", "fæbar", "", "fbar", "f", "bar"]],
      "^foo.*bar": [true,  // case sensitive.
                    false,  // multiline.
                    ["foo bar", "foobar", "foo.....bar", "foo æ bar"],
                    ["xx foo xx bar", "fooba", "fobar", "foo baR", "f oobar", "fæbar", "", "fbar", "f", "bar"]],
      "foo.*bar\$": [true,  // case sensitive.
                     false,  // multiline.
                     ["foo bar", "foobar", "foo.....bar", "foo æ bar"],
                     ["foo xx bar xx", "fooba", "fobar", "foo baR", "f oobar", "fæbar", "", "fbar", "f", "bar"]],
      "^foo.*bar\$": [true,  // case sensitive.
                     false,  // multiline.
                     ["foo bar", "foobar", "foo.....bar", "foo æ bar"],
                     ["foo bar xx", "xx foo bar", "fooba", "fobar", "foo baR", "f oobar", "fæbar", "", "fbar", "f", "bar"]],
  }

  TESTS.do: | source vectors |
    re := RegExp source --case-sensitive=vectors[0] --multiline=vectors[1]
    vectors[2].do: | should-match |
      expect
          re.has-matching should-match
    vectors[3].do: | should-match |
      expect-not
          re.has-matching should-match

newline -> none:
  re := RegExp "foo.bar" --multiline=false
  expect (re.has-matching "foo bar")
  expect-not (re.has-matching "foo\nbar")
  expect-not (re.has-matching "foo\rbar")

  re = RegExp "foo.bar" --multiline=true
  expect (re.has-matching "foo bar")
  expect (re.has-matching "foo\nbar")
  expect (re.has-matching "foo\rbar")

utf -> none:
  re := RegExp "foo.+bar" --multiline=false
  expect (re.has-matching "foo bar")
  expect-not (re.has-matching "foobar")
  expect (re.has-matching "fooæbar")
  expect (re.has-matching "foo€bar")
  expect (re.has-matching "foo☃bar")
  expect (re.has-matching "foo..bar")

  re = RegExp "^sø(en)?\$"
  expect (re.has-matching "søen")
  expect-not (re.has-matching "søe")
  expect (re.has-matching "sø")

  re = RegExp "^sø*\$"
  expect-not (re.has-matching "")
  expect (re.has-matching "s")
  expect (re.has-matching "sø")
  expect (re.has-matching "søø")
  expect-not (re.has-matching "sæø")
  expect-not (re.has-matching "søø.")

  re = RegExp "^s€*\$"
  expect-not (re.has-matching "")
  expect (re.has-matching "s")
  expect (re.has-matching "s€")
  expect (re.has-matching "s€€")
  expect-not (re.has-matching "sæ€")
  expect-not (re.has-matching "s€€.")

  re = RegExp "^s☃*\$"
  expect-not (re.has-matching "")
  expect (re.has-matching "s")
  expect (re.has-matching "s☃")
  expect (re.has-matching "s☃☃")
  expect-not (re.has-matching "s€☃")
  expect-not (re.has-matching "s☃☃.")

  re = RegExp "foo.bar"
  expect (re.has-matching "foo bar")
  expect-not (re.has-matching "foobar")
  expect (re.has-matching "fooæbar")
  expect (re.has-matching "foo€bar")
  expect (re.has-matching "foo☃bar")
  expect-not (re.has-matching "foo..bar")

case -> none:
  re := RegExp "foo.+bar" --case-sensitive=false
  expect (re.has-matching "foo bar")
  expect-not (re.has-matching "foobar")
  expect (re.has-matching "Foo BaR")
  expect-not (re.has-matching "Foo Bax")
  expect-not (re.has-matching "FOOBAR")

  re = RegExp "Søen" --case-sensitive=false
  expect (re.has-matching "Søen")
  expect (re.has-matching "søen")
  expect (re.has-matching "SøEN")
  expect (re.has-matching "SØEN")
  expect (re.has-matching "sØen")
  expect (re.has-matching "..sØen")
  expect-not (re.has-matching "soen")
  expect-not (re.has-matching "söen")

  re = RegExp "Sø*en" --case-sensitive=false
  expect (re.has-matching "Søen")
  expect (re.has-matching "Søøøen")
  expect (re.has-matching "søen")
  expect (re.has-matching "SøEN")
  expect (re.has-matching "SEN")
  expect (re.has-matching "SøØøØøØøøØØEN")
  expect (re.has-matching "sØen")
  expect (re.has-matching "..sØen")
  expect-not (re.has-matching "soen")
  expect-not (re.has-matching "söen")

  re = RegExp "Sø*en" --case-sensitive=false
  expect (re.has-matching "Søen")
  expect (re.has-matching "Søøøen")
  expect (re.has-matching "søen")
  expect (re.has-matching "SøEN")
  expect (re.has-matching "SEN")
  expect (re.has-matching "SøØøØøØøøØØEN")
  expect (re.has-matching "sØen")
  expect (re.has-matching "..sØen")
  expect-not (re.has-matching "soen")
  expect-not (re.has-matching "söen")

  // Sigma test. 'Σ', 'ς', 'σ'
  re = RegExp "Six Σ event" --case-sensitive=false
  expect-not (re.has-matching "Søen")
  expect-not (re.has-matching "Six . event")
  expect-not (re.has-matching "Six .. event")
  expect-not (re.has-matching "Six ... event")
  expect (re.has-matching "six Σ event")
  expect (re.has-matching "six ς event")
  expect (re.has-matching "six σ event")

  re = RegExp "Six Σ event" --case-sensitive=true
  expect-not (re.has-matching "Søen")
  expect-not (re.has-matching "Six . event")
  expect-not (re.has-matching "Six .. event")
  expect-not (re.has-matching "Six ... event")
  expect (re.has-matching "Six Σ event")
  expect-not (re.has-matching "Six ς event")
  expect-not (re.has-matching "Six σ event")

  re = RegExp "foo[a-z]bar" --case-sensitive=false
  expect-not (re.has-matching "foo bar")
  expect-not (re.has-matching "FOO BAR")
  expect (re.has-matching "fooabar")
  expect (re.has-matching "fooAbar")
  expect (re.has-matching "foogbar")
  expect (re.has-matching "fooGbar")
  expect (re.has-matching "foozbar")
  expect (re.has-matching "fooZbar")
  expect-not (re.has-matching "foo@bar")
  expect-not (re.has-matching "foo{bar")
  expect-not (re.has-matching "foo[bar")
  expect-not (re.has-matching "foo`bar")

  re = RegExp "foo[M-d]bar" --case-sensitive=false
  expect-not (re.has-matching "foolbar")
  expect-not (re.has-matching "fooebar")
  expect-not (re.has-matching "fooLbar")
  expect-not (re.has-matching "fooEbar")
  expect (re.has-matching "foombar")
  expect (re.has-matching "fooMbar")
  expect (re.has-matching "foodbar")
  expect (re.has-matching "fooDbar")
  expect (re.has-matching "foo`bar")

char-class:
  re := RegExp "foo[z-ø]bar" --case-sensitive=false
  expect (re.has-matching "foozbar")
  expect (re.has-matching "fooZbar")
  expect-not (re.has-matching "fooxbar")
  expect-not (re.has-matching "fooXbar")
  expect (re.has-matching "fooøbar")
  expect (re.has-matching "fooØbar")
  expect (re.has-matching "fooµbar")      // 0xb5, mu in the Latin1 plane.
  expect (re.has-matching "fooμbar")      // 0x3bc, mu in the greek lower case area.
  expect (re.has-matching "fooΜbar")      // 0x39c, mu in the greek upper case area.
  expect-not (re.has-matching "fooMbar")  // Just a regular M.
  expect-not (re.has-matching "foo€bar")  // 3-byte Unicode char.
  expect-not (re.has-matching "foo☃bar")  // 4-byte Unicode char.

  re = RegExp "foo[^z-ø]bar" --case-sensitive=false
  expect-not (re.has-matching "foozbar")
  expect-not (re.has-matching "fooZbar")
  expect (re.has-matching "fooxbar")
  expect (re.has-matching "fooXbar")
  expect-not (re.has-matching "fooøbar")
  expect-not (re.has-matching "fooØbar")
  expect-not (re.has-matching "fooµbar")   // 0xb5, mu in the Latin1 plane.
  expect-not (re.has-matching "fooμbar")   // 0x3bc, mu in the greek lower case area.
  expect-not (re.has-matching "fooΜbar")   // 0x39c, mu in the greek upper case area.
  expect (re.has-matching "foo€bar")       // 3-byte Unicode char.
  expect (re.has-matching "foo☃bar")       // 4-byte Unicode char.
  expect (re.has-matching "fooMbar")       // Just a regular M.

greedy:
  re := RegExp "foo.{3,}bar"
  expect-not (re.has-matching "foobar")
  expect-not (re.has-matching "foo.bar")
  expect-not (re.has-matching "foo..bar")
  expect     (re.has-matching "foo...bar")
  expect     (re.has-matching "foo....bar")
  expect     (re.has-matching "foo.....bar")
  expect     (re.has-matching "foo......bar")

  // With Unicode characters we mustn't think we are 3 characters in when we
  // are actually only 3 bytes in.
  expect-not (re.has-matching "foo±bar")
  expect-not (re.has-matching "foo±±bar")
  expect     (re.has-matching "foo±±±bar")
  expect     (re.has-matching "foo±±±±bar")
  expect     (re.has-matching "foo±±±±±bar")
  expect     (re.has-matching "foo±±±±±±bar")

  // Try again with a . that can't match newlines
  re = RegExp "foo.{3,}bar"
  expect-not (re.has-matching "foo±bar")
  expect-not (re.has-matching "foo±±bar")
  expect     (re.has-matching "foo±±±bar")
  expect     (re.has-matching "foo±±±±bar")
  expect     (re.has-matching "foo±±±±±bar")
  expect     (re.has-matching "foo±±±±±±bar")

  // Don't let a negative character class match a part of a UTF-8 sequence.
  re = RegExp "foo.*[^f][^f]bar"
  expect-not (re.has-matching "foo€bar")

look-around -> none:
  // Positive look-ahead.
  re := RegExp "foo(?=[a-z]{5})bar"
  expect     (re.has-matching "foobarxx")
  expect     (re.has-matching "..foobarxx..")
  expect     (re.has-matching "..foobarrr..")
  expect     (re.has-matching "..foobarrrrr")
  expect-not (re.has-matching "..foobar....")
  expect-not (re.has-matching "..foobarx...")
  expect     (re.has-matching "..foofoobarxx..")

  // Negative look-ahead.
  re = RegExp "foo(?![a-z]{5})bar"
  expect-not (re.has-matching "foobarxx")
  expect-not (re.has-matching "..foobarxx..")
  expect-not (re.has-matching "..foobarrr..")
  expect-not (re.has-matching "..foobarrrrr")
  expect     (re.has-matching "..foobar....")
  expect     (re.has-matching "..foobarx...")
  expect-not (re.has-matching "..foofoobarxx..")

match -> none:
  // No ().
  re := RegExp ".x.y."
  m := re.first-matching ".x.y."
  expect-equals 0 m.index
  expect-equals 5 m.matched.size

  // Capturing ().
  re = RegExp ".(x.y)."
  m = re.first-matching ".x.y."
  expect-equals 0 m.index
  expect-equals 5 m.matched.size
  expect-equals ".x.y." m[0]
  expect-equals "x.y" m[1]
  expect-equals 1 (m.index 1)
  expect-equals 3 m[1].size

  m = re.first-matching ".x*y."
  expect-equals 0 m.index
  expect-equals 5 m.matched.size
  expect-equals ".x*y." m[0]
  expect-equals "x*y" m[1]
  expect-equals 1 (m.index 1)
  expect-equals 3 m[1].size

  // Capturing and non-capturing ().
  re = RegExp "(.)(?:x.y)(.)"
  m = re.first-matching ".0x1y2."
  expect-equals 1 m.index
  expect-equals 5 m.matched.size
  expect-equals "0x1y2" m[0]
  expect-equals "0" m[1]
  expect-equals "2" m[2]

  // Capturing () in a look-ahead.
  re = RegExp "foo(?=...(..))bar"
  m = re.first-matching "   foobar42  "
  expect-equals "foobar" m[0]  // Capture 0 is the whole match.
  expect-equals "42" m[1]      // Capture 1 is outside of capture 0!

  // Optional () in loop depends on last iteration.
  re = RegExp "(?:(foo)?(bar)?/)*"
  m = re.first-matching "foobar/foobar/foo/"
  expect-equals "foobar/foobar/foo/" m[0]
  expect-equals "foo" m[1]
  expect-equals null m[2]
  m = re.first-matching "foobar/foo/foobar/"
  expect-equals "foobar/foo/foobar/" m[0]
  expect-equals "foo" m[1]
  expect-equals "bar" m[2]

vim --ed-mode/bool=false [create] -> none:
  // In vim mode, plain () are literals.
  re := create.call "(foo-bar)"
  m := re.first-matching "(foo-bar)"
  expect-equals "(foo-bar)" m[0]

  re2 := create.call "\\(foo-bar\\)"
  m2 := re2.first-matching "(foo-bar)"
  expect-equals "foo-bar" m2[0]
  expect-equals "foo-bar" m2[1]

  re3 := create.call "fo\\+-bar+"
  m3 := re3.first-matching "foo-bar+"
  expect-equals "foo-bar+" m3[0]

  re4 := create.call "fo\\{2,3\\}-bar{2}"
  m4 := re4.first-matching "foo-bar{2}"
  expect-equals "foo-bar{2}" m4[0]

  // Even in vim mode, asterisk is not escaped.
  re5 := create.call "fo*bar\\*"
  m5 := re5.first-matching "foobar*"
  expect-equals "foobar*" m5[0]

  // Vim mode has \< and \> instead of \b.
  re6 := create.call "\\<foo\\>"
  m6 := re6.first-matching ".foo."
  expect-equals "foo" m6[0]
  m61 := re6.first-matching "foo."
  expect-equals "foo" m61[0]
  m62 := re6.first-matching ".foo"
  expect-equals "foo" m62[0]
  m63 := re6.first-matching "foo"
  expect-equals "foo" m63[0]
  m64 := re6.first-matching "foofoo"
  expect-equals null m64

  // Matches backslash in Vim mode, word boundary in ed-mode
  re7 := create.call "\\bfoo\\b"
  m7 := re7.first-matching ".foo."
  m71 := re7.first-matching "\x08foo\x08"
  if ed-mode:
    expect-equals "foo" m7[0]
    expect-equals "foo" m71[0]
  else:
    expect-equals null m7
    expect-equals "foo" m71[0][1..4]

  re8 := create.call "\\<.*\\>"
  m8 := re8.first-matching "foo"
  expect-equals "foo" m8[0]
  m81 := re8.first-matching " foo "
  expect-equals "foo" m81[0]
  m82 := re8.first-matching "foo bar"
  expect-equals "foo bar" m82[0]
  m83 := re8.first-matching "[foo bar]"
  expect-equals "foo bar" m83[0]
  m84 := re8.first-matching "øen"  // No unicode support in vim mode either.
  expect-equals "en" m84[0]

  re9 := create.call "fo\\?o"
  m9 := re9.first-matching "foo"
  expect-equals "foo" m9[0]
  m91 := re9.first-matching "fox"
  expect-equals "fo" m91[0]

  // Vim mode has \= as a synonym for \?.
  re10 := create.call "fo\\=o"
  m10 := re10.first-matching "foo"
  m101 := re10.first-matching "fox"
  if ed-mode:
    expect-equals null m10
    expect-equals null m101
  else:
    expect-equals "foo" m10[0]
    expect-equals "fo" m101[0]

  // \d is a literal d in ed mode, but a digit in vim mode.
  re11 := create.call "\\d\\+"
  m11 := re11.first-matching "123"
  m111 := re11.first-matching "1a3"
  m112 := re11.first-matching "a123"
  m113 := re11.first-matching "d123"
  if ed-mode:
    expect-equals null m11
    expect-equals null m111
    expect-equals null m112
    expect-equals "d" m113[0]
  else:
    expect-equals "123" m11[0]
    expect-equals "1" m111[0]
    expect-equals "123" m112[0]
    expect-equals "123" m113[0]

  // An unescaped question mark is a literal, also after a quantifier.
  expect-equals "aa?" ((create.call "a*?").string-matching "aa?")
  expect-equals "aa?" ((create.call "a\\+?").string-matching "aa?")
  expect-equals "a?" ((create.call "a\\??").string-matching "a?")
  expect-equals "aa?" ((create.call "a\\{2\\}?").string-matching "aa?")
  expect-null ((create.call "a*?").string-matching "aa")

// Returns the matched strings and their positions.
all-matches_ re/RegExp subject/string -> List:
  result := []
  re.all-matches subject 0: | match/regexp.Match |
    result.add [match.index, match.matched]
  return result

equal-sign-after-quantifier -> none:
  expect-equals "key==value" ((RegExp "\\w+==\\w+").string-matching "key==value")
  expect-equals "key=value" ((RegExp "\\w+=\\w+").string-matching "a key=value")
  expect-not ((RegExp "^\\w+=\\w+").has-matching "key value")
  expect-equals "a=" ((RegExp "a*=").string-matching "a=")
  expect-equals "aa=" ((RegExp "a{2}=").string-matching "aa=")
  expect-equals "=" ((RegExp "a?=").string-matching "=")

non-greedy -> none:
  expect-equals "" ((RegExp "a*?").string-matching "aa?")
  expect-equals "a" ((RegExp "a+?").string-matching "aa?")
  expect-equals "" ((RegExp "a??").string-matching "aa?")
  expect-equals "aa" ((RegExp "a{2,3}?").string-matching "aaa?")

empty-matches -> none:
  // Matches must not start in the middle of a character.
  expect-structural-equals [[0, ""], [2, ""], [5, ""], [6, "a"], [7, ""]]
      all-matches_ (RegExp "a*") "é€-a"
  expect-structural-equals [[0, ""], [2, ""]]
      all-matches_ (RegExp "\\s*") "é"
  expect-structural-equals [[0, ""]]
      all-matches_ (RegExp "a*") ""

no-match -> none:
  expect-null ((RegExp "a").string-matching "b")
  expect-null ((RegExp "a").first-matching "b")

line-separators -> none:
  expect-structural-equals [[0, "a"], [4, "b"], [8, "c"]]
      all-matches_ (RegExp "^.\$") "a\u2028b\u2029c"
  expect-structural-equals [[0, "é"], [3, "é"]]
      all-matches_ (RegExp "^é\$") "é\né"
  // A character that shares its first byte with the line separator.
  expect-not ((RegExp "a\$").has-matching "a€")
  expect-not ((RegExp "^a").has-matching "€a")

case-insensitive-utf-8 -> none:
  re := RegExp --case-sensitive=false "\\u00e9"
  expect-equals "É" (re.string-matching "É")
  re = RegExp --case-sensitive=false "x\\u20ac\\u00e9"
  expect-equals "X€É" (re.string-matching "X€É")
  re = RegExp --case-sensitive=false "^(é)\\1\$"
  expect (re.has-matching "éÉ")
  expect-not (re.has-matching "éè")
  re = RegExp "^(é+)\\1\$"
  expect (re.has-matching "éééé")
  expect-not (re.has-matching "ééé")

look-ahead-captures -> none:
  // A look-ahead whose captures are discarded when it is backtracked.
  re := RegExp --case-sensitive=false "(?:(?=(a))ab|ac)"
  match := re.first-matching "ac"
  expect-equals "ac" match.matched
  expect-null match[1]
  re = RegExp "(?!(a)b)a"
  match = re.first-matching "abac"
  expect-equals 2 match.index
  expect-null match[1]

sed -> none:
  // Pattern, subject, flags, and the expected match.
  // The expected matches were produced with GNU sed 4.9.
  [
    ["key=[a-z]*", "a key=value", "", "key=value"],
    ["a*?", "aa?", "", "aa?"],
    ["a\\+b\\?", "caab", "", "aab"],
    ["a|b", "a|b", "", "a|b"],
    ["()", "()", "", "()"],
    ["*a", "*a", "", "*a"],
    ["\\+a", "+a", "", "+a"],
    ["\\(*a\\)", "*a", "", "*a"],
    ["b\\|*a", "*a", "", "*a"],
    ["^*a", "*a", "", "*a"],
    ["a\\}", "a}", "", "a}"],
    ["a^b", "a^b", "", "a^b"],
    ["a\$b", "a\$b", "", "a\$b"],
    ["^^a", "^a", "", "^a"],
    ["a\$\$", "a\$", "", "a\$"],
    ["x\\(^a\\)", "xa", "", null],
    ["a\$\\|b", "cab", "", "b"],
    ["a\\{2\\}", "aaa", "", "aa"],
    ["a\\{,2\\}", "aaa", "", "aa"],
    ["a\\{2,\\}", "aaa", "", "aaa"],
    ["a\\+\\?", "aaa", "", "aaa"],
    ["a\\|ab", "ab", "", "ab"],
    ["\\(a\\|ab\\)\\(c\\|bcd\\)", "abcd", "", "abcd"],
    ["\\(ab\\?\\)\\(bcd\\)\\?", "abcd", "", "abcd"],
    ["\\|a", "a", "", "a"],
    ["[]a]*", "]a]", "", "]a]"],
    ["[^]a]", "]ab", "", "b"],
    ["[a\\]", "x\\", "", "\\"],
    ["[\\n]", "n\nx", "", "\n"],
    ["[\\.]*", "\\.x", "", "\\."],
    ["[\\w]", "aw", "", "w"],
    ["[a-]*", "a-b", "", "a-"],
    ["[[:digit:][:upper:]_]*", "aB_1c", "", ""],
    ["[[.-.]]", "a-", "", "-"],
    ["[[=a=]]", "ba", "", "a"],
    ["\\x41\\o102\\d067", "ABC", "", "ABC"],
    ["a\\tb", "a\tb", "", "a\tb"],
    ["\\d", "d", "", "d"],
    ["\\y", "y", "", "y"],
    ["\\(a\\)\\10", "aa0", "", "aa0"],
    ["\\(\\(a\\)\\2\\)", "aa", "", "aa"],
    ["\\(a\\)\\?\\1b", "b", "", null],
    ["\\(a*\\)*\\1b", "b", "", "b"],
    ["\\(é\\)\\1", "éÉ", "I", "éÉ"],
    ["a.b", "a\nb", "", "a\nb"],
    ["a.b", "a\nb", "M", null],
    ["a[^x]b", "a\nb", "M", null],
    ["a\\Wb", "a\nb", "M", "a\nb"],
    ["^b", "a\nb", "", null],
    ["^b", "a\nb", "M", "b"],
    ["a\$", "a\nb", "M", "a"],
    ["a\$", "a\r\nb", "M", null],
    ["\\`b", "a\nb", "M", null],
    ["b\\'", "b\nab", "M", "b"],
    ["\\<b\\w*\\>", "ab bc", "", "bc"],
    ["[[:upper:]]", "a", "I", "a"],
  ].do: | test/List |
    re := RegExp.sed test[0] --multiline=(test[2] == "M") --case-sensitive=(test[2] != "I")
    expect-equals test[3] (re.string-matching test[1])

  match := (RegExp.sed "\\(a*\\)-\\(b\\|bc\\)").first-matching "xaa-bcd"
  expect-equals 1 match.index
  expect-equals "aa-bc" match.matched
  expect-equals "aa" match[1]
  expect-equals "bc" match[2]

  // The prefix match also finds the longest match, but doesn't search.
  re := RegExp.sed "a\\|ab"
  expect-equals "ab" (re.match-as-prefix "xab" 1).matched
  expect-null (re.match-as-prefix "xab" 0)
  expect-structural-equals [[2, "ab"], [5, "a"]]
      all-matches_ re "éab-a"

sed-errors -> none:
  // GNU sed also rejects these.
  [
    "\\{2\\}a",
    "a\\{2",
    "a\\{2}",
    "a\\{x\\}",
    "a\\{3,2\\}",
    "[z-a]",
    "[[:digit:]-z]",
    "[[:foo:]]",
    "[a",
    "\\1",
    "\\(a\\1\\)",
    "\\(a",
    "a\\)",
    "a\\",
  ].do: | pattern/string |
    expect-throws-format-exception_: RegExp.sed pattern

replace -> none:
  js := RegExp "a*"
  sed := RegExp.sed "a*"
  // After replacing "aa", only JavaScript also replaces the empty string before
  // the 'c'.
  expect-equals "-b--c-" (js.replace "baac" --all: "-")
  expect-equals "-b-c-" (sed.replace "baac" --all: "-")
  expect-equals "-baac" (js.replace "baac": "-")
  expect-equals "-baac" (sed.replace "baac": "-")
  expect-equals "-é-€-" (sed.replace "éa€" --all: "-")
  expect-equals "-é-€-" (sed.replace "éaa€a" --all: "-")
  expect-equals "-" (sed.replace "" --all: "-")
  expect-structural-equals [[0, ""], [1, "aa"], [4, ""]]
      all-matches_ sed "baac"

  // Adjacent matches that are not empty are all replaced.
  expect-equals "--b-" ((RegExp.sed "a").replace "aaba" --all: "-")

  swap := RegExp "(\\w+) (\\w+)"
  expect-equals "b a, d c!"
      swap.replace "a b, c d!" --all: | match | "$match[2] $match[1]"
  expect-equals "b a, c d!"
      swap.replace "a b, c d!": | match | "$match[2] $match[1]"

  // The replacement is not searched for more matches.
  expect-equals "aaaa" ((RegExp "a").replace "aa" --all: "aa")

  // No match.
  expect-equals "foo" ((RegExp "x").replace "foo" --all: unreachable)
  expect-equals "foo" ((RegExp "x").replace "foo": unreachable)

expect-throws-format-exception_ [block] -> none:
  exception := catch: block.call
  expect exception is regexp.FormatException

required-substring -> none:
  sed := {
    "foo": "foo",
    "": null,
    ".*": null,
    "foo.*barbaz": "barbaz",
    "foobar.*baz": "foobar",
    "^foo\$": "foo",
    "\\bfoo\\b": "foo",
    "a*foo": "foo",
    "fo*bar": "bar",
    "fo\\{2\\}b": "foob",
    "xo\\{2,\\}b": "xoo",
    "x\\(ab\\)\\{2,3\\}y": "xabab",
    "x\\(ab*cd\\)\\{2\\}y": "cda",
    "\\(.ab\\)\\{2\\}": "ab",
    "\\(b.*a\\)\\{2\\}": "ab",
    "fo\\{0\\}b": "f",
    "x\\(foo\\)y\\1": "xfooy",
    "foo\\|bar": null,
    "xfoo\\|xbar": "x",
    "\\(foo\\|boo\\)k": "ook",
    "\\(foo\\|foo\\)k": "fook",
    "\\(.abcd.\\|.zbcz.\\)": "bc",
    "\\(foo\\|\\)k": "k",
    "a[.]b": "a.b",
    "a\\.b": "a.b",
    "a[xy]bcd": "bcd",
    "[^a]": null,
    "a\\nb": "a\nb",
    "smør\\|xør": "ør",
    "é\\|è": null,  // They have the first byte in common.
  }
  sed.do: | pattern/string expected/string? |
    re := RegExp.sed pattern
    expect-null re.required-substring
    expect-equals expected re.find-required-substring
    expect-equals expected re.required-substring

  js := {
    "foo(?=bar)": "foo",
    "(?!foo)bar": "bar",
    "fo+?b": "fo",
    "(?:ab){1000}": "ab" * 50,
    "a\\x62c": "abc",
  }
  js.do: | pattern/string expected/string |
    expect-equals expected (RegExp pattern).find-required-substring

  // ASCII letters are in lower case if the case is ignored.
  ignore-case := {
    "Foo12-BAR": "foo12-bar",
    "\\(FOO\\|boo\\)K": "ook",
    "[F]oo": "foo",
    "[@\\[`{]Zz": "zz",
    "@\\[^": "@[^",
    "smørREBRØD": "rrebr",
    "É": null,
    "日本X": "日本x",
  }
  ignore-case.do: | pattern/string expected/string? |
    expect-equals expected (RegExp.sed pattern --case-sensitive=false).find-required-substring
  expect-equals "Foo" (RegExp.sed "Foo").find-required-substring

  // ASCII letters are never equivalent to non-ASCII characters, like the Kelvin
  // sign and the long s.
  [0x212a, 0x17f, 0x130, 0x131].do: | rune |
    expect-not ((RegExp.sed "[a-z]" --case-sensitive=false).has-matching (string.from-runes [rune]))
    expect-not ((RegExp.sed "k\\|s\\|i" --case-sensitive=false).has-matching (string.from-runes [rune]))
  expect-equals "ab" (RegExp.vim "x*ab\\+").find-required-substring
