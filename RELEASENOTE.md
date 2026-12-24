# Release note

This is the stable release of Mew 7.1.

## Differences between Mew 7.1 and Mew 6.11

The major version goes up since files written by Mew 7.1 are garbled
by older Mew, and since some settings that worked before need to be
changed, as described below.  Many parts were also reviewed for
security, and all Lisp files now use lexical binding.

### Changes you may notice

* Drafts, `.mew-summary` and Mew's Lisp data files (aliases, refile
  guesses, ...) are now written in UTF-8 instead of ctext, which lost
  characters such as emoji.  Files written by older Mew are still read
  correctly and are converted when saved again.  Once converted, older
  Mew shows their non-ASCII text garbled; rescan to rebuild
  `.mew-summary` if you go back.
  [#301](https://github.com/kazu-yamamoto/Mew/pull/301)
  [#315](https://github.com/kazu-yamamoto/Mew/pull/315)
* HTML messages no longer fetch remote images.  Set
  `mew-html-blocked-images` to nil to fetch them as before.
  [#305](https://github.com/kazu-yamamoto/Mew/pull/305)
* A Message/External-Body part with access-type=local-file is no longer
  read while displaying.  Type C-c C-e to open the file.
  access-type=ftp and anon-ftp are no longer fetched, and only http,
  https and ftp URLs are passed to the browser.
  [#299](https://github.com/kazu-yamamoto/Mew/pull/299)
  [#328](https://github.com/kazu-yamamoto/Mew/pull/328)
* If encrypting or signing a draft failed, sending it again asks
  whether to send it without protection, instead of sending it as it
  is silently.
  [#333](https://github.com/kazu-yamamoto/Mew/pull/333)
* Over a connection without TLS, SSH or stunnel, Mew stops before
  sending a password or a token as it is (PLAIN, LOGIN, XOAUTH2, the
  IMAP LOGIN command and NNTP AUTHINFO).  Use TLS, or set
  `mew-auth-cleartext-allowed` (or `auth-cleartext-allowed` in
  `mew-config-alist`) to allow it.
  [#331](https://github.com/kazu-yamamoto/Mew/pull/331)
* The code for Meadow and for printing on Windows is removed.  To print
  with Notepad, set `lpr-command` to "notepad.exe" and `lpr-switches`
  to ("/p").  mew-win32.el is byte-compiled again.
  [#327](https://github.com/kazu-yamamoto/Mew/pull/327)
  [#400](https://github.com/kazu-yamamoto/Mew/pull/400)
* Unused code is removed, including options which had no effect:
  `mew-ask-newsgroups`, `mew-multipart-icon-position`,
  `mew-use-sorted-thread`, `mew-ssh-number-of-password-prompts`,
  `mew-file-creator` and `mew-prog-image/*`.
  [#350](https://github.com/kazu-yamamoto/Mew/pull/350)
* Before an external viewer opens a part whose file name suffix does
  not fit its Content-Type:, Mew asks for confirmation.  More content
  types (mp4, webp, heic, svg, json, ...) are known, also when
  attaching files.
  [#306](https://github.com/kazu-yamamoto/Mew/pull/306)
* `M-t` (uudecode) asks for the file to write; the name on the "begin"
  line is only the default.
  [#292](https://github.com/kazu-yamamoto/Mew/pull/292)
  [#298](https://github.com/kazu-yamamoto/Mew/pull/298)
* Pick: a key names a field exactly (`message=` no longer matches
  Message-Id:), RFC 2047 encoded header fields are decoded, and, if
  mewl is built with utf8proc, `=` compares with Unicode case folding
  and NFC.
  On Windows, non-ASCII patterns work.  Without iconv, encoded words
  are still decoded, so UTF-8 text and the ASCII part of the others
  (e.g. a mailing list name) can be found.  `./configure
  --disable-iconv` builds mewl without iconv.
  [#275](https://github.com/kazu-yamamoto/Mew/pull/275)
  [#279](https://github.com/kazu-yamamoto/Mew/pull/279)
  [#313](https://github.com/kazu-yamamoto/Mew/pull/313)
  [#342](https://github.com/kazu-yamamoto/Mew/pull/342)
* `incm -c` trusts Content-Length: only when it ends exactly at the
  next "From " line.
  [#295](https://github.com/kazu-yamamoto/Mew/pull/295)
* The default name to save a part to has no directory part and no
  leading dots.  Sending a message to others drops its Bcc:, Dcc: and
  Fcc:.
  [#309](https://github.com/kazu-yamamoto/Mew/pull/309)
* With `mew-master-passwd-type` set to `auth-source`, OAuth2 tokens
  are kept in memory for the session.
  [#308](https://github.com/kazu-yamamoto/Mew/pull/308)
* `C-c C-e` on an HTML part no longer loads remote content or runs
  scripts in the external browser; the file is written in UTF-8.  Use
  `C-u C-u C-c C-e` for a message you trust.
  [#376](https://github.com/kazu-yamamoto/Mew/pull/376)
* The startup demo is removed, and so are `mew-demo`,
  `mew-demo-picture` and `mew-demo-sit-for`.
  [#395](https://github.com/kazu-yamamoto/Mew/pull/395)

### Security

* The C helpers (mewl, mewencode, incm) were audited: out-of-bounds
  accesses, a format string from data, and a uudecode that wrote to
  the file named in the message are fixed.
  [#280](https://github.com/kazu-yamamoto/Mew/pull/280)
  [#292](https://github.com/kazu-yamamoto/Mew/pull/292)
  [#293](https://github.com/kazu-yamamoto/Mew/pull/293)
  [#294](https://github.com/kazu-yamamoto/Mew/pull/294)
  [#295](https://github.com/kazu-yamamoto/Mew/pull/295)
  [#296](https://github.com/kazu-yamamoto/Mew/pull/296)
* The C helpers were reviewed again: mewl rejects malformed patterns
  and keeps descriptors from leaking to the -e child, mewencode
  bounds-checks the gzip header, and incm no longer loses or
  truncates mail when a write fails or a mailbox grows while read.
  [#318](https://github.com/kazu-yamamoto/Mew/pull/318)
  [#319](https://github.com/kazu-yamamoto/Mew/pull/319)
  [#320](https://github.com/kazu-yamamoto/Mew/pull/320)
  [#321](https://github.com/kazu-yamamoto/Mew/pull/321)
  [#324](https://github.com/kazu-yamamoto/Mew/pull/324)
  [#325](https://github.com/kazu-yamamoto/Mew/pull/325)
* mewl no longer accesses memory out of bounds when the iconv of glibc
  skips invalid bytes, e.g. in a ks_c_5601-1987 encoded word.
  [#343](https://github.com/kazu-yamamoto/Mew/pull/343)
* A posted news article no longer carries Bcc: or Dcc:.
  [#300](https://github.com/kazu-yamamoto/Mew/pull/300)
* A forged "bimi=pass" below your server's Authentication-Results: is
  ignored; see `mew-bimi-authserv-id-list`.  Credentials are masked
  in the debug output.  The SSH password is sent only until the
  tunnel is up.
  [#309](https://github.com/kazu-yamamoto/Mew/pull/309)
  [#316](https://github.com/kazu-yamamoto/Mew/pull/316)
* Secrets are kept off command lines, taken from the random device,
  and the temporary directory is created atomically with mode 700
  and is not taken over from someone else.  The password list is
  written with mode 600 while gpg encrypts it.
  [#235](https://github.com/kazu-yamamoto/Mew/pull/235)
  [#239](https://github.com/kazu-yamamoto/Mew/pull/239)
  [#255](https://github.com/kazu-yamamoto/Mew/pull/255)
  [#256](https://github.com/kazu-yamamoto/Mew/pull/256)
  [#330](https://github.com/kazu-yamamoto/Mew/pull/330)
* The backup of a draft ("#1" etc.), which holds the text before
  encryption, is deleted when the draft is sent or killed.  Old ones
  are left as they are.
  [#332](https://github.com/kazu-yamamoto/Mew/pull/332)
* PGP results are read from the status output of GnuPG, and each of
  several signatures is reported.
  [#240](https://github.com/kazu-yamamoto/Mew/pull/240)
  [#272](https://github.com/kazu-yamamoto/Mew/pull/272)
  [#273](https://github.com/kazu-yamamoto/Mew/pull/273)
  [#287](https://github.com/kazu-yamamoto/Mew/pull/287)
* S/MIME results are also read only from the status output, so a
  crafted certificate cannot make a bad signature look good.  Control
  characters are removed from every parameter value.
  [#328](https://github.com/kazu-yamamoto/Mew/pull/328)

### New features

* XOAUTH2 for POP.
  [#224](https://github.com/kazu-yamamoto/Mew/pull/224)
* mewl can be built with utf8proc, also on Windows; Visual C++ 2015
  and later are supported.  On Windows, zlib, iconv and utf8proc are
  taken from vcpkg.
  [#283](https://github.com/kazu-yamamoto/Mew/pull/283)
  [#284](https://github.com/kazu-yamamoto/Mew/pull/284)
  [#313](https://github.com/kazu-yamamoto/Mew/pull/313)
* `./configure EMACS=...` selects the Emacs; `make test` runs the ERT
  tests, which also run on GitHub Actions.
  [#229](https://github.com/kazu-yamamoto/Mew/pull/229)
  [#278](https://github.com/kazu-yamamoto/Mew/pull/278)
  [#288](https://github.com/kazu-yamamoto/Mew/pull/288)
* All Lisp files use lexical binding, and the build fails on a
  byte-compile warning.
  [#244](https://github.com/kazu-yamamoto/Mew/pull/244)–[#254](https://github.com/kazu-yamamoto/Mew/pull/254)
* `C-c C-e` makes HTML safe (Content-Security-Policy, `<meta>` and
  `<link>` disabled) and, if `mew-html-ext-use-xwidget` is non-nil,
  shows it with xwidget-webkit inside Emacs.
  [#376](https://github.com/kazu-yamamoto/Mew/pull/376)
* The case can be chosen by From: (`mew-case-guess-by-from`, also when
  cycling From: with `C-c TAB`), and `mew-case-guess-first-match` uses
  only the first matching guess.
  [#373](https://github.com/kazu-yamamoto/Mew/pull/373)
  [#385](https://github.com/kazu-yamamoto/Mew/pull/385)
* `zz` decompresses gzip parts, such as DMARC reports (`.xml.gz`), as
  well as zip.
  [#391](https://github.com/kazu-yamamoto/Mew/pull/391)

### Bug fixes

* NNTP over STARTTLS works with GnuTLS; client certificates
  (`mew-ssl-client-keycert-list`) are sent; a timed-out TLS connection
  no longer breaks later ones.
  [#302](https://github.com/kazu-yamamoto/Mew/pull/302)
  [#303](https://github.com/kazu-yamamoto/Mew/pull/303)
  [#309](https://github.com/kazu-yamamoto/Mew/pull/309)
* IMAP no longer hangs when a message is gone or the server refuses
  a FETCH; NNTP no longer hangs on a wrong password; a denied OAuth2
  authorization no longer waits forever.
  [#304](https://github.com/kazu-yamamoto/Mew/pull/304)
  [#309](https://github.com/kazu-yamamoto/Mew/pull/309)
* A message with many encoded words in a file name no longer freezes
  Emacs.
  [#307](https://github.com/kazu-yamamoto/Mew/pull/307)
* GB2312 messages are decoded as GBK.
  [#315](https://github.com/kazu-yamamoto/Mew/pull/315)
* On Emacs 31, non-ASCII characters in header field names, IMAP user
  names and Q-encoded words no longer cause errors.
  [#348](https://github.com/kazu-yamamoto/Mew/pull/348)
* Pick decodes encoded words in windows-1255, windows-1258, UTF-16,
  EUC-KR, ks_c_5601-1987 and TIS-620 correctly: the last character is
  no longer lost, UTF-16 follows its BOM, and characters only in CP949
  or CP874 are found.
  [#344](https://github.com/kazu-yamamoto/Mew/pull/344)
* Pick finds the NEC and IBM extensions, such as circled digits, in
  ISO-2022-JP and EUC-JP encoded words with any iconv.
  [#346](https://github.com/kazu-yamamoto/Mew/pull/346)
* Bidirectional control characters such as RLO no longer reorder the
  columns of a Summary line.  Rescan (`s` with range `all`) folders
  scanned before.
  [#340](https://github.com/kazu-yamamoto/Mew/pull/340)
* mewl no longer drops the last byte of a message without a final
  newline, nor the leading "." of the last body line.
  [#336](https://github.com/kazu-yamamoto/Mew/pull/336)
  [#339](https://github.com/kazu-yamamoto/Mew/pull/339)
* Images such as X-Face: and BIMI logos are dropped before printing,
  instead of being printed as blanks.
  [#334](https://github.com/kazu-yamamoto/Mew/pull/334)
* On Windows, mewl rejects a too long folder path instead of leaving
  it unterminated, and reads a folder whose path ends with a CP932
  character whose second byte is "\".
  [#326](https://github.com/kazu-yamamoto/Mew/pull/326)
* XOAUTH2: a refused access token no longer throws away the refresh
  token, an IMAP error continuation is no longer taken as success,
  and a canceled authorization no longer requests a token.
  [#351](https://github.com/kazu-yamamoto/Mew/pull/351)
* With the master password, the password file is saved only when a
  new OAuth2 token is obtained, not on every connection.
  [#352](https://github.com/kazu-yamamoto/Mew/pull/352)
* POP: an XOAUTH2 token refused by Gmail is reported as a wrong token,
  instead of going on with an unauthenticated connection.
  [#353](https://github.com/kazu-yamamoto/Mew/pull/353)
* OAuth2: an authorization started while another one waits for the
  browser is refused, instead of breaking the first one.
  [#354](https://github.com/kazu-yamamoto/Mew/pull/354)
* GnuTLS: Mew's TLS parameters and verification level no longer
  leak into other TLS connections opened while a STARTTLS connection
  is being set up, and nested connections no longer drop them.
  [#355](https://github.com/kazu-yamamoto/Mew/pull/355)
* IMAP: without SASL-IR, the XOAUTH2 token is sent after a
  continuation instead of in the AUTHENTICATE command.
  [#356](https://github.com/kazu-yamamoto/Mew/pull/356)
* OAuth2: a missing client id is reported instead of waiting for the
  browser, and expires_in given as a string is accepted.
  [#357](https://github.com/kazu-yamamoto/Mew/pull/357)
* stunnel: a tunnel is reused only by a case with the same options,
  and "Failed to initialize TLS" is a failure instead of a success.
  [#358](https://github.com/kazu-yamamoto/Mew/pull/358)
* The unused mew-icon-* variables are removed.
  [#359](https://github.com/kazu-yamamoto/Mew/pull/359)
* Compatibility aliases and XEmacs remnants are removed.
  [#360](https://github.com/kazu-yamamoto/Mew/pull/360)
* OAuth2: the state and the code are kept per redirect handler, so
  authorizations on different ports no longer clash.
  [#361](https://github.com/kazu-yamamoto/Mew/pull/361)
* The queue flushed after receiving is the one of the receiving case.
  [#362](https://github.com/kazu-yamamoto/Mew/pull/362)
* Loading the password file is not nested, and its wait is not ended
  by another gpg.
  [#363](https://github.com/kazu-yamamoto/Mew/pull/363)
* A test of nested OAuth2 authorizations no longer fails now and then.
  [#365](https://github.com/kazu-yamamoto/Mew/pull/365)
* Makefile.w32 links zlib of vcpkg as libzs.lib (zlib 1.4) or zs.lib.
  [#364](https://github.com/kazu-yamamoto/Mew/pull/364)
* OAuth2: C-g and `mew-oauth2-auth-timeout` (300 seconds) stop waiting
  for the browser, and without a token the session ends instead of
  sending "nil".
  [#370](https://github.com/kazu-yamamoto/Mew/pull/370)
* IMAP: copying a message to an IMAP folder keeps its Date: as
  INTERNALDATE.
  [#372](https://github.com/kazu-yamamoto/Mew/pull/372)
* Pick: encoded-words in parentheses are decoded, and `head=` decodes
  the encoded-words of every field too.
  [#371](https://github.com/kazu-yamamoto/Mew/pull/371)
* GnuPG: when gpg-agent refuses loopback pinentry, Mew says so instead
  of "No your secret key" or "Master password is wrong!".  The master
  password file also honors `mew-use-pgp-loopback-pinentry`, so it can
  be read through mew-pinentry.
  [#375](https://github.com/kazu-yamamoto/Mew/pull/375)
* IMAP: recovering marks after fetching from a large mailbox takes
  linear time; it used to take hours for some 100,000 messages.
  [#377](https://github.com/kazu-yamamoto/Mew/pull/377)
* A decoded name with a comma or other specials, such as
  "Last, First", is quoted so that a reply does not split it into
  addresses; a quoted name with non-ASCII characters is sent as
  encoded-words instead of an error.
  [#380](https://github.com/kazu-yamamoto/Mew/pull/380)
* mewl prints a fatal error after what it has already output, and a
  pattern token may be up to 1023 bytes everywhere (it was 511 bytes
  on Windows and 8191 bytes with glibc).
  [#384](https://github.com/kazu-yamamoto/Mew/pull/384)
* `s` with the update range keeps the cursor where it was, e.g. below
  the last message after `i`.
  [#386](https://github.com/kazu-yamamoto/Mew/pull/386)
* mewl keeps the order of a letter and an invalid byte after it in
  CP1255 or CP1258 encoded-words with glibc or GNU libiconv.
  [#387](https://github.com/kazu-yamamoto/Mew/pull/387)
* mewl decodes GBK characters in gb2312 and cn-gb encoded-words on
  macOS too, as Mew does.
  [#388](https://github.com/kazu-yamamoto/Mew/pull/388)
* The programs in bin/ build without compiler warnings, and memory
  leaks in mewl and incm are fixed.
  [#389](https://github.com/kazu-yamamoto/Mew/pull/389)
* mew-pinentry accepts passphrases with "%", "\" or leading spaces.
  [#297](https://github.com/kazu-yamamoto/Mew/pull/297)
* Loading or saving passwords no longer hangs when gpg exits while other
  processes in Emacs keep producing output.
  [#404](https://github.com/kazu-yamamoto/Mew/pull/404)
* Native compilation no longer warns that functions are not known to be
  defined.
  [#403](https://github.com/kazu-yamamoto/Mew/pull/403)
* The Japanese manual can be read with the standalone info command;
  most nodes could not be found.
  [#401](https://github.com/kazu-yamamoto/Mew/issues/401)
* POP3 to Microsoft 365 with XOAUTH2 is documented.
  [#290](https://github.com/kazu-yamamoto/Mew/pull/290)
* And many other fixes, e.g.
  [#222](https://github.com/kazu-yamamoto/Mew/pull/222)
  [#225](https://github.com/kazu-yamamoto/Mew/pull/225)
  [#226](https://github.com/kazu-yamamoto/Mew/pull/226)
  [#228](https://github.com/kazu-yamamoto/Mew/pull/228)
  [#230](https://github.com/kazu-yamamoto/Mew/pull/230)
  [#232](https://github.com/kazu-yamamoto/Mew/pull/232)
  [#238](https://github.com/kazu-yamamoto/Mew/pull/238)
  [#261](https://github.com/kazu-yamamoto/Mew/pull/261)
  [#262](https://github.com/kazu-yamamoto/Mew/pull/262)
  [#268](https://github.com/kazu-yamamoto/Mew/pull/268)
  [#282](https://github.com/kazu-yamamoto/Mew/pull/282)
  [#286](https://github.com/kazu-yamamoto/Mew/pull/286)
  [#317](https://github.com/kazu-yamamoto/Mew/pull/317)
  [#322](https://github.com/kazu-yamamoto/Mew/pull/322)
  [#323](https://github.com/kazu-yamamoto/Mew/pull/323)
  [#329](https://github.com/kazu-yamamoto/Mew/pull/329)
  [#338](https://github.com/kazu-yamamoto/Mew/pull/338).

## Differences between Mew 6.11 and Mew 6.10

* Mew now supports Emacs 27.1 or later only.  `mew-time-rfc-to-sortkey`
  ignores the time zone on Emacs 26 because `encode-time` there does not
  accept a single list argument.
* Supporting coming Emacs 31.
* Removing fallback code from the "submission" port to the "smtp" port.
* `mew-smtp-port` is now defined as `"submission"` instead of `"smtp"`.
* Remove STARTTLS parameters for non-STARTTLS connections with GnuTLS
  [#212](github.com/kazu-yamamoto/Mew/pull/212)
* Fix: BIMI logo color
  [#210](github.com/kazu-yamamoto/Mew/pull/210)
* Support "BIMI-Indicator:" Header
  [#208](github.com/kazu-yamamoto/Mew/pull/208)
* Hiding UI-* in Message Mode
  [#204](https://github.com/kazu-yamamoto/Mew/pull/204)
* Fix master password issues. New protocol passwords are saved when
  entered.

## Differences between Mew 6.10 and Mew 6.9

* XOAUTH2 support. Please see Sec 9.13 of the manual.
* Use C.UTF-8 if available to display non-ASCII names for GnuPG
  programs.
  [#179](https://github.com/kazu-yamamoto/Mew/pull/179)
* Enable IPv6 support of stunnel by default.
  [#177](https://github.com/kazu-yamamoto/Mew/pull/177)
* Add GnuTLS support.
  [#175](https://github.com/kazu-yamamoto/Mew/pull/175)
* Supporting stunnel >=5.15 only.
  [#174](https://github.com/kazu-yamamoto/Mew/pull/174)
* Separately check if stunnel supports 'foreground', 'pid' and
  'syslog' options.
  [#171](https://github.com/kazu-yamamoto/Mew/pull/170)
* Use configured file names as relative paths from mew-home.
  [#170](https://github.com/kazu-yamamoto/Mew/pull/170)
* And several bug fixes.

## Differences between Mew 6.9 and Mew 6.8

* Mew now supports Emacs 26.1 or later only.
* Supporting coming Emacs 29.
* Supporting "stunnel" 5.15.
* Supporting native compilation.
* `mew-smtp-port` now supports Unix domain socket.  If it is set to an
  absolute pathname such as "/var/run/msp.sock", Mew will use it as a
  Unix domain socket.  The value of `mew-smtp-server` will be ignored.
  This feature requires `make-network-process` introduced since Emacs
  22.
* Some bug fixes.

## Differences between Mew 6.8 and Mew 6.7

* Mew now supports Emacs 24.3 or later only.
* Supporting "stunnel" 5.
* Supporting GnuPG 2.1.23 or later.
  The command name should be "gpg" instead of "gpg2".
  Put the following to your "~/.gnupg/gpg.conf".

```
no-auto-key-retrieve
auto-key-locate local
```

* Using LibreOffice (soffice) on Unix by default.

## Differences between Mew 6.7 and Mew 6.6

* Security fix for GnuPG.
* GnuPG 2.1 is supported only for master password, not for PGP/MIME
  and S/MIME.

## Differences between Mew 6.6 and Mew 6.5

* Better image supports.
* The body encoded with Base64/Quoted-Printable is decoded.
* Catching up to the latest GnuPG.
* Support of ISO-2022-JP-3 was removed in favor of UTF-8.
* The speed to move the cursor in Summary mode got much faster.
* Supporting stunnel 5.

##  Differences between Mew 6.5 and Mew 6.4

* Catching up to latest "stunnel".
* Catching up to Ruby 1.9.
* Highlighting HTML produced by "w3m".

## Differences between Mew 6.4 and Mew 6.3

* Zip support for reading and composing.
* Many bug fixes.

## Differences between Mew 6.3 and Mew 6.2

* Mew 6.3 works on Emacs 23 properly.
* Mew 6.2 does not work on Emacs 21. This bug has been fixed.

## Differences between Mew 6.2 and Mew 6.1

* Edit mode has been implemented.
* The encoding of format=flowed has been implemented.
* IMAP mark synchronization has been implemented.
* "V" (i.e "smew") became much faster. You MUST re-create the DB
  with "cmew -f".
* "k/" and "k?" can be used even while updating the DB.

## Differences between Mew 6.1 and Mew 5.2

* Configuration in ".mew.el", especially of mew-config-alist is
  simplified. See the config2 node in info.
* Virtual mode is categorized to Selection and Thread. You can create
  Selection by keyword, dialog, sorting, and so on. You can make
  Thread even of Selection as well as of Summary.
* "S" is now virtual sort creating Selection. Physical sort is
  assigned to "M-s".
* Mew now supports Emacs 21.4 or later only. Please use Emacs 22.x
  unless you have a particular reason. Mew does support Emacs 23.x.
* Punycode is supported. Mew now can display internationalized domain
  names.
* "Z" collects a folder list according to the current world.
  No numeric argument is necessary any more.
* "_" toggles a long line: normal, long, wrapped.
* You can use gmail with IMAP.
* Configuration in ".mew.el" is simplified between Mew 5.2 and Mew
  6.1.  Almost all old configuration works. However, if you are using
  complex configuration, please translate it to the new one. See the
  config2 node in info. Complex configuration includes:

    - `mew-header-alist`
    - `mew-refile-guess-alist`
    - `mew-inbox-action-alist`

## Differences between Mew 5.2 and Mew 5.1

* Full S/MIME support based on GnuPG 2.
	http://www.mew.org/feature/smime.html.en
	http://www.mew.org/feature/smime.html.ja
* Automatic resizing for large JPEG/PNG images.
* Hyper Estraier support.
	http://www.mew.org/feature/est.html.en
	http://www.mew.org/feature/est.html.ja

## Differences between Mew 5.1 and Mew 4.2

* The ".mew" suffix is introduced for OS level search mechanisms.
* OS level search mechanisms including Spotlight, Windows Desktop
  Search, Google Desktop are integrated.
* The mechanism of master password was implemented.
  Set mew-use-master-passwd to t to use it.
* When sending a message, if your SMTP server requires user
  authentication, Mew asks you to input your password. You don't have
  to configure mew-smtp-user anymore.
* In Draft mode, addresses which are not considered safe turn red.
  See mew-safe-addresses, mew-warn-addresses, mew-safe-domains, and
  mew-warn-domains.
* You can securely save your passwords to a file with a master
  password.
* "li" copies a message to an IMAP folder.
* "I" now works in Thread mode.
* "C-cC-e" in Summary has been drastically improved.
* "C-cC-t" and "C-cC-y" in Summary were obsoleted.
* 'mew-inbox-action-alist' can be set in 'mew-config-alist'.
* "v" in Summary mode displays line numbers when off.
* "C-uj" in Summary mode jumps to the message whose message number is
  specified.
* "C-uB" decomposes any attached files.
* If you want to put the 'D' mark to duplicated messages
  whose bodies are identical (ie spams), set 
  mew-summary-form-mark-spam to t.
* All variables can be defined in ".mew.el". You don't have to
  set specific variables in ".emacs".

## Differences between Mew 4.2 and Mew 4.1

* mew-nmz.el has been integrated. You can search messages with
  keyword DB. For more information, see info.
* "C-uw" prepares a draft whose To: is the address on From: of the
  current message.
* "e" in Summary can convert any mark to new one.
* S/MIME has been supported. (alpha stage)
* IMAP UTF-7 support. You can use non-ASCII characters for folder
  names.
* TLS has been supported.
* Fixing a bug of SSL.
* Drag and Drop composing has been supported.
* Many small bug fixes.

## Differences between Mew 4.1 and Mew 3.2

* Summary mode format
	- Parts of message bodies are displayed.
	- Message number disappeared.
	- "=" displays its message number.
	- Refile information overrides its body part in Summary mode.
	- 'mew-scan-form*' is now 'mew-summary-form*'.
	- "j" now jumps to a message with line number instead of its
	  message number.
	- You can still pack messages by "O" in a local folder.

* A new mark scheme
	- Marks are preserved even if Emacs is terminated.
	- The unread mark 'U' is introduced. 
	- The multi mark '@' is obsoleted. 
	- To handle multiple messages, use the target mark '*'. 
	- To preserve the target mark '*', use the escape mark '$'.
	- You can create Virtual mode for unread messages by
	  "C-um/" + 'U'.

* Summary mode
	- Refile information is logged. See "Mail/Refilelog".
	- You can pick or grep for a region as well as the entire
          folder. ("?" and "'")
	- You can rename and remove folders. ("Rd" and "Rr")

* Message mode

	- If To:/Cc: contains many addresses, they are covered with a
	  invisible veil except the first four lines. To toggle the
	  veil, type "zv".

* Virtual mode
	- You can pick or grep if the Virtual mode is created of
	  a one physical folder.
	- You can make a thread if the Virtual mode is created of
	  a one physical folder.

* Draft mode
	- You can complete addresses even if they have the same user
          name. See 'mew-use-full-alias'.
	- Fixing a bug of 'mew-make-message-hook' so that ispell-message
	  works.

* IMAP
	- A new name space. You can omit the unnecessary prefix,
          "inbox."!
	- Fcc: %backup
	- Invalid cache messages are marked with "#".
	- Invalid cache messages can be created even online (by "x").
	- IMAP messages are cached with the same UID number.
	- Transition mechanism from POP to IMAP is provided.
	  M-x mew-summary-from-local-to-imap copies messages on a
	  local file system to an IMAP server.

* NetNews

	- NetNews articles are now gained access by article numbers
	  instead of Message-Id:. Articles are cached with the same
	  article number.

* Spam filter
	- Mew side filtering when scanning/retrieving. 
	  See 'mew-inbox-action-alist'.
	- Mew side filtering by a command. ('"')
	- IMAP server side filtering. See 'mew-imap-spam-field'.
	- Learning as spam or ham. ("ls" and "lh")

* Network
	- POP/IMAP/SMTP/NNTP preserves its status even if its
	  connection is lost by accident.

* Other
	- "mewls" is now called "mewl" so that both "mewls" or Mew 2/3
          and "mewl" for Mew 4 co-exist.

## Differences between Mew 3.2 and Mew 3.1

* If SSL/SSH is used for message retrieval by POP/IMAP/NNTP,
  it is notified in mode line ("Sec" or a lock image).
* Supporting Emacs 21.3.50's native UTF-8.
* Translation between Latin 0 and Latin 1.
* A certificate of an SSL server can be verified. For this, "stunnel"
  v3 and v4 are supported and support for "openssl s_client" is
  obsoleted.
* Supporting X-Face: on Emacs 21. To use X-Face: on any Emacsen,
  install both the "compface" package and the "netpbm" package.
* Obsoleting the following variables:
	mew-noreplyto-to-list
	mew-noreplyto-cc-list
	mew-replyto-to-list
	mew-replyto-cc-list
	mew-fromme-to-list
	mew-fromme-cc-list
  And defining the following variables:
	mew-reply-all-alist
	mew-reply-sender-alist
	mew-reply-fromme-alist
  This change enables support for NetNews and non-standard fields
  such as Mail-Folloup-To:.
* New commands in Summary mode.
	"\", "M-\", "m/"
* Many bug fixes.

## Differences between Mew 3.1 and Mew 2.2

* Supporting Darwin.
* The structure of folder list is changed. Type "1Z" once after
  upgrading to Mew 3.1
* You can enter folder search mode by typing C-s and C-r in
  minibuffer.
* Off-line version of "x", namely "lx", is introduced.
* "x" became much faster thanks to a new algorithm of mew-dir-messages().
* A new range "sync" is defined.
* IMAP and NNTP are supported.
* +mdrop is renamed to $inbox.

## Differences between Mew 2.2 and Mew 2.1

* mew-summary-toggle-8bit is bound to "z8" instaed of "8".
* "0"-"9" are bound to digit-argument. So, for example, we can type
  "10d" instead of "C-u10d".
* yes-or-no-p is replaced by y-or-n-p.
* Minor bug fixes.

## Differences between Mew 2.1 and Mew 2.0

* XML is well supported.

* "c" in Summary works like "copy" (by specifying the current folder)
  while "o" does like "move".

* "," and C-cC-i are integrated. Use "," to display a part as it is.
  C-cC-i now acts like view-file.

* Both ":" and C-cC-l is now friendly for ":".

* +mdrop is implemented. You can remove messages on your POP server
  visually.

* Sort (s) and pack (O) became much faster.

* contrib/incdir now moves messages in the "cur" directory as well as
  the "new" directory if the "-a" option is specified.

* The "Type 'I'" message is displayed in the minibuffer, not in the body
  of a message marked with 'T'.

* The "Type 'T'" message is displayed in the minibuffer when CT: of an
  attach file is unknown and the default CT: is chosen.

* mew-case-guess-when-composed works well now.

* "Sort region" (C-uS) now revives.

* A header for a Bcc: message is now well-prepared.

* mew-thread-column is now obsoleted. Put 't' in mew-scan-form to
  specify the position of thread indentation.

* Asking Subject: before "Really send this message? ". And asking Fcc:
  if folders do not exist.

* The "phrase:addr1,addr2;" notation is allowed in Addrbook if and
  only if it doesn't recurse when expanded.

* Some workaround for broken POP servers.

* Many other small bug fixes.

## Differences between Mew 2 and Mew 1.94

* Mew 2 has thrown away Emacs 19, Mule 2.3, XEmacs 20.4.

* Mew 2 has thrown away IM and is being implemented purely by Elisp
  with two C commands, 'mewencode' and 'mewls'.

* Thread is supported. The key bindings of most thread commands 
  start with "t". For example, typing "tt" makes thread.

* Both Multipart/Alternative and Multipart/Related are supported.
  Use ":" to display the entire structure.

* Sophisticated POP support. POP biff is supported.

* 8bit clean. If mew-use-8bit is non-nil, 8bit charset in a body is
  sent without any MIME encoding(i.e. CTE: 8bit).  If this is nil,
  8bit charset in a body is sent with an appropriate MIME
  encoding(e.g. CTE: quoted-printable).  Also, 8bit messages to be
  attached are converted into 7bit.

  8bit messages to be signed are also converted into 7bit. This is
  required by the Multipart/Signed spec.

  mew-use-8bit is nil by default to avoid accidents.

* Preview. Typing C-cC-m in Draft mode puts the composed message to
  +queue. You can preview messages to be send in +queue with 
  Summary mode.	

  If you are in Summary mode, typing C-cC-c sends all messages in
  +queue. "i" in Summary mode also flushes all messages in +queue
  since mew-auto-flush-queue is default to t.

  Typing C-cC-c in Draft sends the draft without preview.

* MIME editor. Typing "E" (i.e. reediting) in Summary mode leads you
  Draft mode. If the target is multipart, attachments are prepared.

* In attachments, you can specify charset both for input and output.
  "C" specifies the charset parameter for a Text/* object.  
  "I" specifies a input coding-system for a text file.

* Header mode is created for resending and sending the same content
  to different destinations.

* C-cC-l makes use of autoconf of a specified language.

* Mew 2 is liberal for many kinds of broken messages.

## Differences between 1.94 and 1.93

* Auto input-method selection. Typing C-cC-y or C-cC-t in Draft mode
  automatically selects input-method on X/Emacs 20 or later.

  For example, Germany can be represented by both iso-8859-1 and
  iso-8859-1. When you received a Germany message in iso-8859-2, it
  would be nice if latin-2-postfix is selected for input-method. To
  implement this, put the following to your .emacs.

```elisp
(setq mew-charset-input-method-alist
      '(("iso-8859-1" . "latin-1-postfix")
	("iso-8859-2" . "latin-2-postfix")))
```

* "y" in Summary mode is now able to save the raw format of message
  (i.e. header fields are not decoded). You can safely forward saved 
  messages.

* Multiple "inbox"es with IM Config are supported.

* "D" in Summary mode removes all messages in the +trash folder.

* Summary mode is now really multi-lingualized thanks to IM.

* Aliases and Petname are integrated into Addrbook. To register expansion
  rules and/or personal information, type [C-u]C-cC-a in Summary
  mode.

* The cache prefetch mechanism is implemented. You can read messages
  very quickly in Summary mode.

* Thanks to the cache prefetch mechanism, the non-MIME analysis sub-mode,
  which is provided for rapid reading, becomes meaningless. So, M-a was
  throw away. Use "," if you want to see a message in the raw format.

* GNUPG support. To select PGPv2/PGPv5/GNUPG, type C-cC-v in Summary 
  mode.

* Imget's password and PGP passphrase can be cached. You can now survive
  without impwagent.

    - Set mew-use-cached-passwd t.
    - Set mew-use-pgp-cached-passphrase to t.

* C-c{C-s,C-p,C-b,C-r} can work even if draft contains attachments.

* Automatic PGP protection for all drafts or drafts replying to 
  encrypted messages is supported. 
  See mew-protect-privacy-{always,encrypted}.

* C-cC-p in Summary mode can handle old-fashioned PGP messages.

* "." can decrypt messages which you failed to decrypt before.

* Unknown Multipart/{Signed,Encrypted} is treated as a single part.

* C-u Z saves the update folder file to ~/Mail/.folders. So, Mew can 
  assume that this file exist by default. Concludingly the bootstrap
  becomes faster. mew-use-folders-file-p is now default to `t'. 

* You can customize Mew so that the directory previously used is 
  preserved. See, mew-{summary,draft}-preserve-dir. See also
  mew-summary-trace-directory.

* You can display text/html by a running netscape.
  Put the following in .emacs.

```elisp
(setq mew-prog-text/html-arg-hack 'mew-prog-text/html-netscape-remote)
```

* Range is asked only when you interactively execute "s".

* The key binding of FIB commands were changed with the C-cC-f prefix.

* Getting along with the mail-user-agent convention.

* Many IMAP4-friendly hacks.

* Many many bug fixes. And many many optimizations.

## Differences between 1.93 and 1.92

* Copyright of Mew conforms ``AS IS'' instead of GPL2.

* Mew now supports IMAP4 and qmail mailbox.

* immv, imrm, and imclean are implemented by Elisp. So, "x" in Summary
  mode became much faster. Other commands became faster as well.

* Multipart format in Summary mode and Draft mode are integrated.

* Neat support for IM Config. Please refer to info for more information.

* mew-opt-highlight-* -> mew-use-highlight-*.

* mew-field-{,in}visible were obsoleted. Use mew-field-spec instead.

* Hankaku kana is converted into zenkaku kana if exists.

* Safely ignores unknown charset in a header.

* message/partial and text/html are supported.

* Ad-hoc PGP 5 support.

* Content-Disposition: support.

* Neat reporting mechanism of PGP/MIME.

* Many many bug fixes.

## Differences between 1.93 and 1.70

* Mew uses IM Perl5 instead of MH. Mew will never support MH again.

* Mew works on OS/2, Win95, and WNT as well as on UNIX.

* Mew doesn't ask you to input y or n in Summary mode though it used
  to do so. Please follow instructions which Mew displays.

* Deleting messages on Summary mode(i.e. the D mark) means refiling to
  the +trash folder. If in +trash folder, messages marked with 'D' are
  really removed. You can customize this action. See
  mew-msg-rm-policy for details.

* "N" and "P" in Summary mode move the cursor onto only messages
  marked with '*'. To skip parts, call "n" or "p" with "C-u".

* The default folder name of draft changed from "+drafts" to "+draft"
  so that its length became equal to "+inbox" and "+trash".

* Some key-bindings in Draft mode were changed to keep C-c "key" for
  users.

  - C-cM  -> C-cC-a
  - C-cu  -> C-cC-l
  - C-cy  -> C-cC-t

* C-cC-u(undo) in Draft mode works for any kinds of messages. For this
  reason, mew-mime-compose-folder-delete is set 'delete by default.

* PGP/MIME became very stable. And verification message turned more
  informational.

	e.g. "No public key" -> "No his/her public key"

  C-cC-u works even for PGP shortcuts.

* Refile scheme was changed much.

    - mew-auto-folder-alist             -> mew-refile-guess-alist
    - mew-refile-folder-guess-functions -> mew-refile-guess-control

* Pick interface(for "?", "/", and "V") was changed. Examples are below:

```
to=mew-dist
to=kazu & cc=kazu
```

* Burst("B") on Summary mode is now really cool.

* Subject is displayed for Message/Rfc822 if Content-Description: is empty.

* "C-uZ" on Summary mode saves Mail/.folders if mew-use-folders-file-p. 
  If mew-use-folders-file-p is t, Mew loads Mail/.folders at boot time.

* Many similar codes were integrated.

* Some function names were changed.

    - mew-mark-process-all-folders -> mew-mark-clean-up-all
    - (Remove kill-emacs-hook from .emacs if it contains
    - mew-mark-process-all-folders.)

* Some variables were changed.

    - Each members of mew-folders-ignore must start with "+" or "=".
    - Value of mew-folders-default-folder must start with "+" or "=".

* Support RFC 2047(aka MIME header encoding/decoding) precisely.

* Color is now used by default. Remove configurations concerned with
  fonts from each hooks!.
