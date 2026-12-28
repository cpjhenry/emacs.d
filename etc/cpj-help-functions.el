;;; cpj-help-functions.el --- Custom help screens  -*- lexical-binding: t; -*-
;;; commentary:

;;; code:
(require 'kf-library)

(defconst my/emacs-help "EMACS

<ROPT>-…	   			MacOS alt keys
C-x 8 …					Emacs alt keys

M-X						extended command (buffer)
M-TAB					completion at point

C-TAB | C-x ← | →		switch buffer
C-k | C-S-DEL			kill EOL | line
C-DEL | (fn)-C-BS 		kill word ← →
C-g						abort action
C-s | C-r				search forward | back
C-/ | C-?  			   	undo | redo
C-x h					select all text
M-q | M-S-q				fill | un-fill paragraph
M-|						pipe region
M-;						comment (do-what-I-mean)
C-l						re-centre top
C-M-l					reposition window
M-r						move to top
M-s o					occur
C-SPC					mark | un-mark
C-x a g					define abbreviation
C-x n n	| C-x n w		narrow | widen buffer
C-x x g					revert buffer (quickly)
C-x x t					toggle truncated lines
C-x C-q					toggle read-only mode

C-q C-l      			<FF>
C-x [ | C-x ]			<FF> bk | fwd

M-:						evaluate (interactive)
C-M-x					evaluate current function
C-M-;					evaluate region
C-x C-e					evaluate last standard expression (sexp)

C-u 0 C-M-\\   			remove indent
C-u C-x r N				number lines

\f
ORG-MODE

A-b						cpj/org-emphasize-bold
A-i						cpj/org-emphasize-italic

A-c						cpj/org-toggle-checkbox-dwim

S-TAB					cycle visibility
C-'						cycle agenda
C-c a					agenda
C-c c					capture
C-c l					store link
C-c C-l					edit link
C-c C-s					schedule
C-c C-x C-a				archive
S-←   | S-→ ↑↓ 			status
M-←   | M-→ ↑↓ 			heading
M-↑   | M-↓				move subtree
M-S-↑ | M-S-↓			move item
C⏎    | M-⏎				new head / item
M-S-⏎					new TODO / ☑︎
C-c C-c					tick ☑︎ / edit tag
C-u C-c C-c				adds ☑︎ to list
C-c C-t					TODO / DONE
C-c / t					TODO tree
C-c * | C-c -			headline | item
C-c ^					sort
C-c C-q					tag

C-c TAB					toggle table column width

\f
Calendar

C-<spc> ... M-=			number of days between mark and point" "Emacs help")
(kf-gen-displayer my/emacs-help "Display Emacs help." "*Emacs cheat-sheet*")

(defconst cpj/vt-escapes "vt sequences:

<esc>[1~    - Home     <esc>[16~   -          <esc>[31~   - F17
<esc>[2~    - Insert   <esc>[17~   - F6       <esc>[32~   - F18
<esc>[3~    - Delete   <esc>[18~   - F7       <esc>[33~   - F19
<esc>[4~    - End      <esc>[19~   - F8       <esc>[34~   - F20
<esc>[5~    - PgUp     <esc>[20~   - F9       <esc>[35~   -
<esc>[6~    - PgDn     <esc>[21~   - F10
<esc>[7~    - Home     <esc>[22~   -
<esc>[8~    - End      <esc>[23~   - F11
<esc>[9~    -          <esc>[24~   - F12
<esc>[10~   - F0       <esc>[25~   - F13
<esc>[11~   - F1       <esc>[26~   - F14
<esc>[12~   - F2       <esc>[27~   -
<esc>[13~   - F3       <esc>[28~   - F15
<esc>[14~   - F4       <esc>[29~   - F16
<esc>[15~   - F5       <esc>[30~   -" "vt terminal escape sequences")

(kf-gen-displayer cpj/vt-escapes "Display vt terminal escape sequences." "*vt sequences*")

(defconst cpj/cm-keys "C-M keys:

C-M-<delete>	backward-kill-sexp
C-M-<home>		beginning-of-defun
C-M-<end>		end-of-defun
C-M-<up>		backward-up-list
C-M-<down>		down-list
C-M-@			mark-sexp
C-M-a			beginning-of-defun
C-M-b			backward-sexp
C-M-c			exit-recursive-edit
C-M-d			down-list
C-M-e			end-of-defun
C-M-f			forward-sexp
C-M-h			mark-defun
C-M-i			complete-symbol
C-M-j			default-indent-new-line
C-M-k			kill-sexp
C-M-l			reposition-window
C-M-n			forward-list
C-M-o			split-line
C-M-p			backward-list
C-M-r			isearch-backward-regexp
C-M-s			isearch-forward-regexp
C-M-u			backward-up-list
C-M-v			scroll-other-window
C-M-w			append-next-kill
C-M-y			undo-yank
C-M-\\			indent-region
C-M-_			undo-redo
C-M-SPC			mark-sexp
C-M-%			query-replace-regexp
C-M-,			xref-go-forward
C-M-.			xref-find-apropos
C-M-/			dabbrev-completion
C-M-;			eval-region

C-M-S-l			recenter-other-window
C-M-S-v			scroll-other-window-down" "C-M key bindings")

(kf-gen-displayer cpj/cm-keys "C-M key bindings" "*C-M keys*")

(defconst cpj/Hanke-Henry "                                Hanke-Henry Permanent Calendar (HHPC)

    January                         February                        March
    Mo  Tu  We  Th  Fr  Sa  Su      Mo  Tu  We  Th  Fr  Sa  Su      Mo  Tu  We  Th  Fr  Sa  Su
     1   2   3   4   5   6   7               1   2   3   4   5                       1   2   3
     8   9  10  11  12  13  14       6   7   8   9  10  11  12       4   5   6   7   8   9  10
    15  16  17  18  19  20  21      13  14  15  16  17  18  19      11  12  13  14  15  16  17
    22  23  24  25  26  27  28      20  21  22  23  24  25  26      18  19  20  21  22  23  24
    29  30                          27  28  29  30                  25  26  27  28  29  30  31
    --------------------------      --------------------------      --------------------------
    April                           May                             June
    Mo  Tu  We  Th  Fr  Sa  Su      Mo  Tu  We  Th  Fr  Sa  Su      Mo  Tu  We  Th  Fr  Sa  Su
     1   2   3   4   5   6   7               1   2   3   4   5                       1   2   3
     8   9  10  11  12  13  14       6   7   8   9  10  11  12       4   5   6   7   8   9  10
    15  16  17  18  19  20  21      13  14  15  16  17  18  19      11  12  13  14  15  16  17
    22  23  24  25  26  27  28      20  21  22  23  24  25  26      18  19  20  21  22  23  24
    29  30                          27  28  29  30                  25  26  27  28  29  30  31
    --------------------------      --------------------------      --------------------------
    July                            August                          September
    Mo  Tu  We  Th  Fr  Sa  Su      Mo  Tu  We  Th  Fr  Sa  Su      Mo  Tu  We  Th  Fr  Sa  Su
     1   2   3   4   5   6   7               1   2   3   4   5                       1   2   3
     8   9  10  11  12  13  14       6   7   8   9  10  11  12       4   5   6   7   8   9  10
    15  16  17  18  19  20  21      13  14  15  16  17  18  19      11  12  13  14  15  16  17
    22  23  24  25  26  27  28      20  21  22  23  24  25  26      18  19  20  21  22  23  24
    29  30                          27  28  29  30                  25  26  27  28  29  30  31
    --------------------------      --------------------------      --------------------------
    October                         November                        December
    Mo  Tu  We  Th  Fr  Sa  Su      Mo  Tu  We  Th  Fr  Sa  Su      Mo  Tu  We  Th  Fr  Sa  Su
     1   2   3   4   5   6   7               1   2   3   4   5                       1   2   3
     8   9  10  11  12  13  14       6   7   8   9  10  11  12       4   5   6   7   8   9  10
    15  16  17  18  19  20  21      13  14  15  16  17  18  19      11  12  13  14  15  16  17
    22  23  24  25  26  27  28      20  21  22  23  24  25  26      18  19  20  21  22  23  24
    29  30                          27  28  29  30                  25  26  27  28  29  30  31
    --------------------------      --------------------------      --------------------------
                                                                    Xtra
                                                                    Mo  Tu  We  Th  Fr  Sa  Su
                                                                     1   2   3   4   5   6   7"
  "Hanke-Henry Permanent Calendar")

(kf-gen-displayer cpj/Hanke-Henry "Display Hanke-Henry Permanent Calendar." "*HHPC*")

(defconst cpj/british-currency "BRITISH CURRENCY

PRE-DECIMAL £-s-d
12 pence (d) = 1 shilling (s)
20 shillings (s) = 1 pound (£)

'/-' NOTATION
1/1/1 = 1£ 1s 1d
1/- = 1s 0d

DECIMAL (1971)
100 pence (p) = 1 pound (£)

CANADA (1859)
100 cents (¢) = 1 dollar ($)

NOTES

The abbreviation for the old penny, d, was derived from the Roman
denarius, and the abbreviation for the shilling, s, from the Roman
solidus. The shilling was also denoted by the slash symbol, also called
a solidus for this reason, which was originally an adaptation of the
long s. The symbol '£', for the pound, is derived from the first letter
of the Latin word for pound, libra.

The sovereign is a British gold coin with a nominal value of one pound
sterling (£1) and contains 0.2354 troy oz of pure gold. Struck since
1817, it was originally a circulating coin that was accepted in Britain
and elsewhere in the world; it is now a bullion coin and is sometimes
mounted in jewellery. In addition, circulation strikes and proof
examples are often collected for their numismatic value. In most recent
years, it has borne the design of Saint George and the Dragon on the
reverse; the initials (B P) of the designer, Benedetto Pistrucci, are
visible to the right of the date.

The guinea (/ˈɡɪniː/; commonly abbreviated gn., or gns. in plural) was
a coin, minted in Great Britain between 1663 and 1814, that contained
approximately one-quarter of an ounce of gold. The name came from the
Guinea region in West Africa, from where much of the gold used to make
the coins was sourced. It is valued at one pound and one shilling (21
shillings, £1.05 in decimal notation).

The silver crown was a denomination of sterling coinage worth 1⁄4 of one
pound, or 5 shillings, or 60 (old) pence.

A common slang term for the pound unit is 'quid' (singular and plural).
The term may have come from Latin quid via the common phrase quid pro
quo, literally, 'what for what'." "British and Canadian Currency")

(kf-gen-displayer cpj/british-currency "British and Canadian Currency." "*currency*")

(defconst cpj/measurements "UNITS OF MEASURE

LENGTH												AREA
12 inches			=	1 foot						144 sq. inches		=	1 square foot
3 feet				=	1 yard						9 sq. feet			=	1 square yard
22 yards			=	1 chain						4840 sq. yards		=	1 acre
10 chains			=	1 furlong					64 acres			=	1 city block
8 furlongs			=	1 mile						640 acres			=	1 square mile
5280 feet			=	1 mile						1 sq. mile			=	1 section
1760 yards			=	1 mile						36 sections			=	1 township
													1 range				=	1 township E-W (6 mi.)
VOLUME
1728 cu. inches		=	1 cubic foot
27 cu. feet			=	1 cubic yard

CAPACITY (DRY) US				   					CAPACITY (LIQUID)
2 pints				=	1 quart						20 fluid ounces (UK)=	1 pint
8 quarts			=	1 peck						16 fluid ounces (US)=	1 pint
4 pecks				=	1 bushel					4 gills				=	1 pint
													2 pints				=	1 quart
													4 quarts			=	1 gallon (8 pints)

MASS												TROY WEIGHTS
437.5 grains		=	1 ounce						24 grains			=	1 pennyweight
16 ounces			=	1 pound (7000 grains)		20 pennyweights		=	1 ounce (480 grains)
14 pounds			=	1 stone						12 ounces			=	1 pound (5760 grains)
8 stones (112 lbs.)	=	1 hundredweight [cwt] (UK)
100 pounds			=	1 hundredweight [cwt] (US)
20 cwt				=	1 ton (2240 pounds) (UK)
20 cwt				=	1 ton (2000 pounds) (US)

APOTHECARIES' MEASURES								APOTHECARIES' WEIGHTS
20 minims			=	1 fl.scruple		   		20 grains			=	1 scruple
3 fl.scruples		=	1 fl.drachm (dram)			3 scruples	   		=	1 drachm
8 fl.drachms (drams)=	1 fl.ounce					8 drachms			=	1 ounce (480 grains)
20 fl.ounces (UK)	=	1 pint						12 ounces			=	1 pound (5760 grains)
16 fl.ounces (US)	=	1 pint

\f
OBSCURE MEASUREMENTS

LENGTH
1 hand				=	4 in.		(17 hands is a good horse)
1 span				=	9 in.
1 cubit				=	18 in.		(originally 21.8 in. / 18.3 in. / 17.5 in.)
1 stadium			=	202 yds.
1 Roman mile		=	5000 ft.
1 league			=	3 mi.

LENGTH (SURVEY)
1 link				=	0.66 ft
1 pole (rod)		=	25 links (5.5 yds.)
1 chain				=	100 links

LENGTH (NAUTICAL)
1 fathom			=	6 ft.
1 cable				=	100 fathoms (600 ft.)
1 nau. mile			=	1.15 miles

AREA
1 rood				=	1,210 sq. yards

MASS
1 oz.				=	2 shekels

\f
IMPERIAL LIQUID MEASURES

+---------+-----------+-----------+-----------+------------+-----------+-----------+
|         |           |           |           | 1/2 fl oz  |   1 tbsp  |   3 tsp   |
+---------+-----------+-----------+-----------+------------+-----------+-----------+
|         |           |           |   1/8 cup |   1 fl oz  |   2 tbsp  |   6 tsp   |
+---------+-----------+-----------+-----------+------------+-----------+-----------+
|         |           |           |   1/4 cup |   2 fl oz  |   4 tbsp  |   12 tsp  |
+---------+-----------+-----------+-----------+------------+-----------+-----------+
|         |           |           |   1/2 cup |   4 fl oz  |   8 tbsp  |   24 tsp  |
+---------+-----------+-----------+-----------+------------+-----------+-----------+
|         |  1/4 qt   |  1/2 pt   |    1 cup  |   8 fl oz  |  16 tbsp  |   48 tsp  |
+---------+-----------+-----------+-----------+------------+-----------+-----------+
|         |  1/2 qt   |   1 pt    |    2 cups |  16 fl oz  |           |           |
+---------+-----------+-----------+-----------+------------+-----------+-----------+
| 1/4 gal |   1 qt    |   2 pt    |    4 cups |  32 fl oz  |           |           |
+---------+-----------+-----------+-----------+------------+-----------+-----------+
| 1/2 gal |   2 qt    |   4 pt    |    8 cups |  64 fl oz  |           |           |
+---------+-----------+-----------+-----------+------------+-----------+-----------+
| 1 gal   |   4 qt    |   8 pt    |   16 cups | 128 fl oz  |           |           |
+---------+-----------+-----------+-----------+------------+-----------+-----------+

\f
CANADIAN MEASUREMENTS

| Imperial      | Symbol | CA     | UK                  | US                  |
|---------------|--------|--------|---------------------|---------------------|
| pint          | pt     |        | 20 fl oz   | 568 ml | 16 fl oz   | 473 ml |
| cup           | c      | 250 ml | 10 fl oz   | 284 ml | 8  fl oz   | 237 ml |
| tumbler       |        |        | 6.6 fl oz  | 190 ml | 8  fl oz   | 235 ml |
|               |        |        |            |        |            |        |
| 60            |        | 1.75 L | 62 fl oz   |        | 59 fl oz   |        |
| 40            |        | 1.14 L | 40 fl oz   |        | 39 fl oz   |        |
| bottle (26)   |        | 750 ml | 26 fl oz   |        | 25 fl oz   |        |
| soft drink    |        | 284 ml | 15.5 fl oz | 440 ml | 20 fl oz   | 591 ml |
| mickey        |        | 375 ml | 13.2 fl oz | 390 ml | 12.7 fl oz | 380 ml |
| beer          |        | 341 ml | 12 fl oz   | 341 ml | 12 fl oz   | 355 ml |
| wineglass     | wgf    |        |            |        | 2 fl oz    |  59 ml |
| teacup (gill) | tcf    |        | 5 fl oz    | 142 ml | 4 fl oz    | 118 ml |
| shot          | jig    |        | 1.5 fl oz  |  43 ml | 1.5 fl oz  |  44 ml |
" "Units of measurement")

(kf-gen-displayer cpj/measurements "Units of measurement." "*measurements*")

(defconst cpj/tencodes "TEN-CODES

 1   Receiving poorly                  41   On foot patrol
 2   Receiving well                    42   Vehicle location                  	 101  Emergency Kiosk break
 3   Stop transmission                 43   Fight in progress					 103  Coffee break
 4   Acknowledgement                   44   Arriving on scene					 105  Radio Difficulties -- standby
 5   Relay                             45   Death or Fatality					 106  Investigating insecure area
 6   Busy - standby unless urgent      47   Crime in progress					 107  Lot watch
 7   Out of service                    48   Escort required (Staff, Money...)
 8   In service                        50   Accident
 9   Repeat                            51   Tow truck needed
10   Req. perm. to go on Secure Chan.  52   Ambulance or medical assist. needed
11   Disregard last transmission       56   Missing patient report
12   Unauthorized listener present     60   Subj. is negative         (not on form)
13   Weather and road conditions       61   Subj. has record - not wanted (on form)
14   Urgent Care Response              62   Subject possibly wanted
15   Suspicious vehicle / person       63   Subject positive hit
16   Pick up prisoner at . . .         64   Proceed with caution
17   On assignment                     65   Assist re a 10-64 individual
18   Complete assignment quickly       70   Message for all units - prepare to copy
19   Return to . . .                   77   Bylaw officer required
20   What is your location?            78   Need assistance
21   Call . . . by telephone           80   Noise complaint
23   Bylaw Hit List Check              87   Desk duty / dispatch / report writing
26   Detaining subject, expedite       88   Open security doors
27   Parking complaint                 89   Close security doors
28   Vehicle registration information  90   General Alarm (specify location)
29   Check records/permit for wanted   92   Person in custody
30   Improper use of radio             93   Blockade, set up roadblock
33   Emergency                         94   Clear from blockade
35   Major crime alert                 95   Person believed dangerous
36   Correct time                      98   Confidential message(s)
38   Investigation alert               100  Bomb threat" "10 Codes")

(kf-gen-displayer cpj/tencodes "Ten-codes" "*Ten-codes*")

(defconst cpj/ninetwo "92 CODE
|------+---------------------------------------+------+-------------------------------------------|
| Code | Text                                  | Code | Text                                      |
|------+---------------------------------------+------+-------------------------------------------|
|   1  | Wait a minute.                        |  25  | Busy on another wire.                     |
|   2  | Very Important.                       |  26  | Put on ground wire.                       |
|   3  | What time is it?                      |  27  | Priority, very important.                 |
|   4  | Where shall I go ahead?               |  28  | Do you get my writing?.                   |
|   5  | Anything? (Have you business for me?) |  29  | Private, deliver in sealed envelope.      |
|   6  | I am ready.                           |  30  | No more --- the end.                      |
|   7  | Are you ready?                        |  31  | Form 31 train order.                      |
|   8  | Close your key, stop breaking.        |  32  | I understand that I am to ....            |
|   9  | Priority business. Wire Chief's call. |  33  | Answer is paid.                           |
|  10  | Keep this circuit closed.             |  34  | Message for all officers.                 |
|  12  | Do you understand?                    |  35  | You may use my signal to answer this.     |
|  13  | Understand?                           |  37  | Inform all interested.                    |
|  14  | What is the weather?                  |  39  | Important, with priority on through wire. |
|  15  | For you and others to copy.           |  44  | Answer promptly by wire.                  |
|  17  | Lightning here.                       |  55  | Important.                                |
|  18  | What's the trouble?                   |  73  | Best Regards.                             |
|  19  | Form 19 train order.                  |  77  | I have a message for you.                 |
|  21  | Stop for meal.                        |  88  | Love and kisses.                          |
|  22  | Wire test.                            |  91  | Superintendent's signal.                  |
|  23  | All stations copy.                    |  92  | Deliver Promptly.                         |
|  24  | Repeat this back.                     | 134  | Who is at the key?                        |
|------+---------------------------------------+------+-------------------------------------------|

A wire signal is a brevity code used by telegraphers to save time and cost when sending long
messages. The best-known code was the 92 Code adopted by Western Union in 1859. The code was
designed to reduce bandwidth consumption over telegraph lines, thus speeding transmissions by
using a numerical code system for frequently used phrases." "The 92 Brevity Code")

(kf-gen-displayer cpj/ninetwo "92 Code" "*92 CODE*")

(defconst cpj/qdays "Quarter / Cross-Quarter / Scottish Quarter Days

| Date   | Day         | England | Scotland |
|--------+-------------+---------+----------|
| 2  Feb | Candlemas   | +1/4    | 1/4      |
| 25 Mar | Lady Day    | 1/4     |          |
| 1  May | May Day     | +1/4    |          |
| 15 May | Whitsun     |         | 1/4      |
| 24 Jun | Quarter Day | 1/4     |          |
| 1  Aug | Lammas      | +1/4    | 1/4      |
| 29 Sep | Michaelmas  | 1/4     |          |
| 1  Nov | All Saints' | +1/4    |          |
| 11 Nov | Martinmas   |         | 1/4      |
| 25 Dec | Quarter Day | 1/4     |          |
" "The Quarter, Cross-Quarter, and Scottish Quarter Days.")

(kf-gen-displayer cpj/qdays "Quarter Days." "*Quarter Days*")

(defconst cpj/chol "Holidays in China

| Festival                     | Meaning                            |
|------------------------------+------------------------------------|
| Spring Festival 春节         | Chinese New Year                   |
| Lantern Festival 元宵节      | Last Day of New Year's Celebration |
| Qingming Festival 清明节     | Tomb-Sweeping Day                  |
| Dragon Boat Festival 端午节  | Double Five; good luck             |
| Double Seven Festival 七夕节 | Chinese Valentine's Day            |
| Mid-Autumn Festival 中秋节   | Chinese Thanksgiving               |
| Ghost Festival 中元节        | Chinese All Hallows' Eve           |
| Double Nine Festival 重阳节  | Chongyang; drive away danger       |
" "Holidays in China.")

(kf-gen-displayer cpj/chol "Holidays in China." "*Holidays in China*")


;;; auto-generate function key table

(defvar my/function-key-labels
  '((kmacro-start-macro-or-insert-counter	.	"start-macro")
    (kmacro-end-or-call-macro				.	"end-macro")
	(toggle-frame-fullscreen				.	"fullscreen")
    (toggle-fill-column-center				.	"fill-column-center")
    (my/jinx-correct-all					.	"jinx")
    (help-command							.	"help")
    (2C-command								.	"2C"))
  "Abbreviated command names for the function-key reference.")

(defun my/function-keys ()
  "Display effective function-key bindings for the current buffer.
The \"Emacs\" column identifies unchanged Emacs 31 default bindings."
  (interactive)
  (let ((source (buffer-name))
        (stock '((1  . help-command)
                 (2  . 2C-command)
                 (3  . kmacro-start-macro-or-insert-counter)
                 (4  . kmacro-end-or-call-macro)
                 (10 . menu-bar-open)
                 (11 . toggle-frame-fullscreen)))
        rows)
    (dotimes (i 12)
      (let* ((n (1+ i))
             (keys
              (mapcar
               (lambda (mod)
                 (key-binding (kbd (format "%s<f%d>" mod n))))
               '("" "S-" "C-" "M-" "C-M-" "s-" "A-")))
             (labels
              (mapcar
               (lambda (binding)
                 (cond
                  ((null binding) "--")
                  ((symbolp binding)
                   (or (alist-get binding my/function-key-labels)
                       (symbol-name binding)))
                  ((keymapp binding) "prefix")
                  ((functionp binding) "lambda")
                  (t "macro")))
               keys)))
        (push (format "| F%d | %s | %s | %s |\n"
                      n (car labels)
                      (if (and (car keys)
                               (eq (car keys) (alist-get n stock)))
                          "Y" "")
                      (string-join (cdr labels) " | "))
              rows)))
    (require 'org-table)
    (with-help-window "*Function Keys*"
      (princ (format "Function keys in %s\n\n" source))
      (princ
       (with-temp-buffer
         (insert "|-\n"
                 "| Key | no mod | Emacs | S | C | M | C-M | s | A |\n"
                 "|-\n")
         (mapc #'insert (nreverse rows))
         (insert "|-\n")
         (goto-char (point-min))
         (org-table-align)
         (buffer-string))))))

(provide 'cpj-help-functions)

;;; cpj-help-functions.el ends here

;; Local Variables:
;; tab-width: 4
;; eval: (orgtbl-mode 1)
;; write-contents-functions: (elisp-check-literal-form-feeds)
;; End:

; LocalWords:  kf un sexp esc PgUp PgDn isearch dabbrev eval Su Xtra
; LocalWords:  denarius Benedetto ˈɡɪni gn gns drachm drachms nau Req
; LocalWords:  elisp 春节 元宵节 清明节 端午节 七夕节 中秋节 中元节
; LocalWords:  重阳节 Chongyang orgtbl center lbs
