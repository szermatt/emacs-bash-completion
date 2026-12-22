;;; bash-completion-test.el --- Tests bash-completion.el -*- lexical-binding: t -*-
;; Copyright (C) 2009 Stephane Zermatten

;; Author: Stephane Zermatten <szermatt@gmx.net>

;; This program is free software: you can redistribute it and/or
;; modify it under the terms of the GNU General Public License as
;; published by the Free Software Foundation; either version 2 of the
;; License, or (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see
;; `http://www.gnu.org/licenses/'.


;;; Commentary:
;;
;; This file defines unit and integrations ERT tests for
;; `bash-completion' that don't rely on a bash process.
;;

;;; History:
;;

;;; Code:
(require 'bash-completion)
(require 'cl-lib)
(require 'ert)

(defmacro bash-completion-test-with-buffer (content &rest body)
  "Create a temporary buffer with CONTENT and execute BODY.

The return value is the one returned by BODY."
  `(with-temp-buffer
     (insert ,content)
     (goto-char (point-min))
     (progn ,@body)))


;; ---------- unit tests
(ert-deftest bash-completion-join-test ()
  (should (equal "a hello world b c"
		 (bash-completion-join '("a" "hello" "world" "b" "c"))))
  (should (equal "a 'hel'\\''lo' world b c"
		 (bash-completion-join '("a" "hel'lo" "world" "b" "c"))))
  (should (equal "a 'hello world' b c"
		 (bash-completion-join '("a" "hello world" "b" "c"))))
  (should (equal "ls -l /a/b '/a/b c' '/a/b'\\''c' '$help/d'"
		 (bash-completion-join '("ls" "-l" "/a/b" "/a/b c" "/a/b'c" "$help/d")))))

(ert-deftest bash-completion-tokenize-test ()
  (should (equal '("a" "hello" "world" "b" "c")
		 (bash-completion-test-with-buffer
		  "a hello world b c"
		  (bash-completion-strings-from-tokens
		   (bash-completion-tokenize 1 (point-max))))))

  ;; extra spaces and newline
  (should (equal '("a" "hello" "\n" "world" "b" "c")
  		 (bash-completion-test-with-buffer
  		  "  a  hello \n world \t b \r c  "
  		  (bash-completion-strings-from-tokens
  		   (bash-completion-tokenize 1 (point-max))))))

  ;; escaped spaces
  (should (equal '("a" "hello world" "b" "c")
  		 (bash-completion-test-with-buffer
  		  "a hello\\ world b c"
  		  (bash-completion-strings-from-tokens
  		   (bash-completion-tokenize 1 (point-max))))))

  ;; double quotes
  (should (equal '("a" "hello world" "b" "c")
  		 (bash-completion-test-with-buffer
  		  "a \"hello world\" b c"
  		  (bash-completion-strings-from-tokens
  		   (bash-completion-tokenize 1 (point-max))))))

  ;; escaped double quotes
  (should (equal '("a" "-\"hello world\"-" "b" "c")
  		 (bash-completion-test-with-buffer
  		  "a \"-\\\"hello world\\\"-\" b c"
  		  (bash-completion-strings-from-tokens
  		   (bash-completion-tokenize 1 (point-max))))))

  ;; single quotes
  (should (equal '("a" "hello world" "b" "c")
  		 (bash-completion-test-with-buffer
  		  "a \"hello world\" b c"
  		  (bash-completion-strings-from-tokens
  		   (bash-completion-tokenize 1 (point-max))))))

  ;; quotes containing newline
  (should (equal '("a" "hello\nworld" "b" "c")
  		 (bash-completion-test-with-buffer
  		  "a \"hello\nworld\" b c"
  		  (bash-completion-strings-from-tokens
  		   (bash-completion-tokenize 1 (point-max))))))

  ;; escaped single quotes
  (should (equal '("a" "-'hello world'-" "b" "c")
		 (bash-completion-test-with-buffer
		  "a '-\\'hello world\\'-' b c"
		  (bash-completion-strings-from-tokens
		   (bash-completion-tokenize 1 (point-max))))))

  ;; complex quote mix
  (should (equal '("a" "hello world bc" "d")
		 (bash-completion-test-with-buffer
		  "a hel\"lo w\"o'rld b'c d"
		  (bash-completion-strings-from-tokens
		   (bash-completion-tokenize 1 (point-max))))))

  ;; unescaped semicolon
  (should (equal '("to" "infinity" ";" "and beyond")
  		 (bash-completion-test-with-buffer
  		  "to infinity;and\\ beyond"
  		  (bash-completion-strings-from-tokens
  		   (bash-completion-tokenize 1 (point-max))))))

  ;; unescaped &&"
  (should (equal '("to" "infinity" "&&" "and beyond")
		 (bash-completion-test-with-buffer
		  "to infinity&&and\\ beyond"
		  (bash-completion-strings-from-tokens
		   (bash-completion-tokenize 1 (point-max))))))

  ;;unescaped ||"
  (should (equal '("to" "infinity" "||" "and beyond")
		 (bash-completion-test-with-buffer
		  "to infinity||and\\ beyond"
		  (bash-completion-strings-from-tokens
		   (bash-completion-tokenize 1 (point-max))))))

  ;; quoted ;&|"
  (should (equal '("to" "infinity;&|and" "beyond")
		 (bash-completion-test-with-buffer
  		  "to \"infinity;&|and\" beyond"
  		  (bash-completion-strings-from-tokens
  		   (bash-completion-tokenize 1 (point-max))))))

  ;; stops at end even inside an unclosed quote
  (should (equal '("echo" "an unclosed ")
		 (bash-completion-test-with-buffer
		  "echo 'an unclosed \nquote'\n"
		  (bash-completion-strings-from-tokens
		   (bash-completion-tokenize 1 19))))))

(ert-deftest bash-completion-tokenize-with-comments ()
  (should (equal '("echo" "a#b")
        	 (bash-completion-test-with-buffer
		  "echo a#b"
		  (bash-completion-strings-from-tokens
		   (bash-completion-tokenize 1 (point-max))))))

  (should (equal '("echo" "a")
        	 (bash-completion-test-with-buffer
		  "echo a #b"
		  (bash-completion-strings-from-tokens
		   (bash-completion-tokenize 1 (point-max))))))

  (should (equal '("echo" "a")
        	 (bash-completion-test-with-buffer
		  "echo a # b"
		  (bash-completion-strings-from-tokens
		   (bash-completion-tokenize 1 (point-max))))))

  (should (equal '("echo" "a" "\n" "echo" "b")
        	 (bash-completion-test-with-buffer
		  "echo a # e o l\necho b"
		  (bash-completion-strings-from-tokens
		   (bash-completion-tokenize 1 (point-max))))))

  (should (equal '("\n" "echo" "b")
        	 (bash-completion-test-with-buffer
		  "# comment at start\necho b"
		  (bash-completion-strings-from-tokens
		   (bash-completion-tokenize 1 (point-max))))))

  (should (equal '("echo" "a" ";" "\n" "echo" "b")
        	 (bash-completion-test-with-buffer
		  "echo a;# comment\necho b"
		  (bash-completion-strings-from-tokens
		   (bash-completion-tokenize 1 (point-max))))))

  (should (equal '("echo" "# not a comment")
        	 (bash-completion-test-with-buffer
		  "echo \"# not a comment\""
		  (bash-completion-strings-from-tokens
		   (bash-completion-tokenize 1 (point-max))))))

  (should (equal '("echo" "a" "=" "#b")
        	 (bash-completion-test-with-buffer
		  "echo a=#b"
		  (bash-completion-strings-from-tokens
		   (bash-completion-tokenize 1 (point-max) "=")))))

  (should (equal '("echo" "a")
        	 (bash-completion-test-with-buffer
		  "echo a # comment\necho b"
		  (bash-completion-strings-from-tokens
		   (bash-completion-tokenize 1 12))))))

(ert-deftest bash-completion--parse-test ()
  (let ((wordbreaks "@><=;|&(:'\""))
    ;; cursor at end of word
    (should (equal
             (bash-completion--make
              :line "a hello world"
              :cword 2
              :words '("a" "hello" "world")
              :stub-start 9
              :stub "world"
              :unparsed-stub "world"
              :wordbreaks wordbreaks)
	   (bash-completion-test-with-buffer
	    "a hello world"
	    (bash-completion--parse (point-min) 14 wordbreaks))))

  ;; some words separated by spaces, cursor after the last space
  (should (equal
           (bash-completion--make
            :line "a hello "
            :cword 2
            :words '("a" "hello" "")
            :stub-start 9
            :stub ""
            :unparsed-stub ""
            :wordbreaks wordbreaks)
           (bash-completion-test-with-buffer
            "a hello "
            (bash-completion--parse (point-min) 9 wordbreaks))))

  ;; complex multi-command line
  (should (equal
           (bash-completion--make
            :line "ZORG=t make -"
            :cword 4
            :words '("ZORG" "=" "t" "make" "-")
            :stub-start 27
            :stub "-"
            :unparsed-stub "-"
            :wordbreaks wordbreaks)
           (bash-completion-test-with-buffer
            "cd /var/tmp ; ZORG=t make -"
            (bash-completion--parse (point-min) 28 wordbreaks))))

  ;; multiple commands on multiple lines
  (should (equal
           (bash-completion--make
            :line "make -"
            :cword 1
            :words '("make" "-")
            :stub-start 18
            :stub "-"
            :unparsed-stub "-"
            :wordbreaks wordbreaks)
           (bash-completion-test-with-buffer
            "cd /var/tmp\nmake -"
            (bash-completion--parse (point-min) (point-max) wordbreaks))))

  ;; pipe
  (should (equal
           (bash-completion--make
            :line "sort -"
            :cword 1
            :words '("sort" "-")
            :stub-start 20
            :stub "-"
            :unparsed-stub "-"
            :wordbreaks wordbreaks)
           (bash-completion-test-with-buffer
            "ls /var/tmp | sort -"
            (bash-completion--parse (point-min) 21 wordbreaks))))

  ;; escaped semicolon
  (should (equal
           (bash-completion--make
            :line "find -name '*.txt' -exec echo {} ';' -"
            :cword 7
            :words '("find" "-name" "*.txt" "-exec" "echo" "{}" ";" "-")
            :stub-start 38
            :stub "-"
            :unparsed-stub "-"
            :wordbreaks wordbreaks)
           (bash-completion-test-with-buffer
            "find -name '*.txt' -exec echo {} ';' -"
            (bash-completion--parse (point-min) 39 wordbreaks))))

  ;; at var assignment
  (should (equal
           (bash-completion--make
            :line "A=f ZORG=t"
            :cword 5
            :words '("A" "=" "f" "ZORG" "=" "t")
            :stub-start 24
            :stub "t"
            :unparsed-stub "t"
            :wordbreaks wordbreaks)
           (bash-completion-test-with-buffer
            "cd /var/tmp ; A=f ZORG=t"
            (bash-completion--parse (point-min) 25 wordbreaks))))

  ;; stub is a subset of last word (bash 3)
  (should (equal
           (bash-completion--make
            :line "export PATH=/bin:/usr/bi"
            :cword 5
            :words '("export" "PATH" "=" "/bin" ":" "/usr/bi")
            :stub-start 18
            :stub "/usr/bi"
            :unparsed-stub "/usr/bi"
            :wordbreaks wordbreaks)
           (bash-completion-test-with-buffer
            "export PATH=/bin:/usr/bi"
            (bash-completion--parse (point-min) (point-max) wordbreaks))))

  ;; last word is split according to COMP_WORDBREAKS (bash 4)
  (should (equal
           (bash-completion--make
            :line "export PATH=/bin:/usr/bi"
            :cword 5
            :words '("export" "PATH" "=" "/bin" ":" "/usr/bi")
            :stub-start 18
            :stub "/usr/bi"
            :unparsed-stub "/usr/bi"
            :wordbreaks wordbreaks)
           (bash-completion-test-with-buffer
            "export PATH=/bin:/usr/bi"
            (bash-completion--parse (point-min) (point-max) wordbreaks))))

  ;; with escaped quote
  (should (equal
           (bash-completion--make
            :line "cd /vcr/shows/Dexter's"
            :cword 1
            :words '("cd" "/vcr/shows/Dexter's")
            :stub-start 4
            :stub "/vcr/shows/Dexter's"
            :unparsed-stub "/vcr/shows/Dexter\\'s"
            :wordbreaks wordbreaks)
           (bash-completion-test-with-buffer
            "cd /vcr/shows/Dexter\\'s"
            (bash-completion--parse (point-min) 24 wordbreaks))))

  ;; with escaped quote, bash 4
  (should (equal
           (bash-completion--make
            :line "cd /vcr/shows/Dexter's"
            :cword 1
            :words '("cd" "/vcr/shows/Dexter's")
            :stub-start 4
            :stub "/vcr/shows/Dexter's"
            :unparsed-stub "/vcr/shows/Dexter\\'s"
            :wordbreaks wordbreaks)
           (bash-completion-test-with-buffer
            "cd /vcr/shows/Dexter\\'s"
            (bash-completion--parse (point-min) 24 wordbreaks))))

  ;; with double quote
  (should (equal
           (bash-completion--make
            :line "cd /vcr/shows/Dexter's"
            :cword 1
            :words '("cd" "/vcr/shows/Dexter's")
            :stub-start 4
            :stub "/vcr/shows/Dexter's"
            :unparsed-stub "\"/vcr/shows/Dexter's"
            :open-quote ?\"
            :wordbreaks wordbreaks)
           (bash-completion-test-with-buffer
            "cd \"/vcr/shows/Dexter's"
            (bash-completion--parse (point-min) 24 wordbreaks))))

  ;; with single quote
  (should (equal
           (bash-completion--make
            :line "cd /vcr/shows/Dexter's"
            :cword 1
            :words '("cd" "/vcr/shows/Dexter's")
            :stub-start 4
            :unparsed-stub "'/vcr/shows/Dexter'\\''s"
            :stub "/vcr/shows/Dexter's"
            :open-quote ?'
            :wordbreaks wordbreaks)
           (bash-completion-test-with-buffer
            "cd '/vcr/shows/Dexter'\\''s"
            (bash-completion--parse (point-min) 27 wordbreaks))))

  ;; just one space, cursor after it
  (should (equal
           (bash-completion--make
            :line ""
            :cword 0
            :words '("")
            :stub-start 2
            :stub ""
            :unparsed-stub ""
            :wordbreaks wordbreaks)
           (bash-completion-test-with-buffer
            " "
            (bash-completion--parse (point-min) 2 wordbreaks))))))

(ert-deftest bash-completion-parse-complete-options ()
  (bash-completion-test-with-buffer
   "complete -F _cdargs_aliases cdb"
   (should (equal '("-F" "_cdargs_aliases")
                  (bash-completion--parse-complete-options))))
  (bash-completion-test-with-buffer
   "complete -F complete_projects pro"
   (should (equal '("-F" "complete_projects")
                  (bash-completion--parse-complete-options))))
  (bash-completion-test-with-buffer
   "complete -o plusdir -o default -F complete_projects pro"
   (should (equal '("-o" "plusdir" "-o" "default" "-F" "complete_projects")
                  (bash-completion--parse-complete-options))))
  (bash-completion-test-with-buffer
   "complete -F _first first
    complete -F _second second"
   (should (equal '("-F" "_first")
                  (bash-completion--parse-complete-options))))
  (bash-completion-test-with-buffer
   "complete -o default -W 'home
home.lan' scp"
   (should (equal '("-o" "default" "-W" "home\nhome.lan")
                  (bash-completion--parse-complete-options)))))

(ert-deftest bash-completion-generate-line-test ()
  ;; no custom completion
  (let ((default-directory "/test")
        (bash-completion-use-separate-processes t))
    (should
     (equal (concat "cd &>/dev/null /test"
                    " && __ebcompgen -o default -- worl")
            (bash-completion-generate-line
             (bash-completion--make
              :line "hello worl"
              :words '("hello" "worl")
              :stub "worl"
              :unparsed-stub "worl"
              :cword 1))))

    ;; custom completion no function or command
    (should (equal
             "cd &>/dev/null /test && __ebcompgen -A -G '*.txt' -- worl"
             (bash-completion-generate-line
              (bash-completion--make
               :line "zorg worl"
               :words '("zorg" "worl")
               :stub "worl"
               :unparsed-stub "worl"
               :cword 1
               :compgen-args '("-A" "-G" "*.txt")))))

    ;; custom completion function
    (should (equal
             (concat
              "cd &>/dev/null /test && "
              "__EBCWRAPPER='COMP_LINE='\\''zorg blah worl'\\''; "
              "COMP_POINT=$(( 1 + ${#COMP_LINE} )); COMP_CWORD=2; "
              "COMP_WORDS=( zorg blah worl ); "
              "__zorg zorg worl blah' "
              "__ebcompgen -F __ebcwrapper -- worl")
             (bash-completion-generate-line
              (bash-completion--make
               :line "zorg blah worl"
               :words '("zorg" "blah" "worl")
               :cword 2
               :stub "worl"
               :unparsed-stub "worl"
               :compgen-args '("-F" "__zorg")))))

    ;; custom completion command
    (should (equal
             (concat
              "cd &>/dev/null /test && "
              "__EBCWRAPPER='COMP_LINE='\\''zorg worl'\\''; "
              "COMP_POINT=$(( 1 + ${#COMP_LINE} )); "
              "COMP_CWORD=1; "
              "COMP_WORDS=( zorg worl ); "
              "__zorg zorg worl zorg' "
              "__ebcompgen -F __ebcwrapper -- worl")
             (bash-completion-generate-line
              (bash-completion--make
               :line "zorg worl"
               :words '("zorg" "worl")
               :cword 1
               :stub "worl"
               :unparsed-stub "worl"
               :compgen-args '("-C" "__zorg")))))

    ;; command completion
    (should (equal
             "cd &>/dev/null /test && __ebcompgen -b -c -a -A function -- worl"
             (bash-completion-generate-line
              (bash-completion--make
               :line "worl"
               :words '("worl")
               :cword 0
               :stub "worl"
               :unparsed-stub "worl"))))))

(ert-deftest bash-completion--find-last-test ()
  (should (equal nil (bash-completion--find-last ?a "xxxxx")))
  (should (equal 3 (bash-completion--find-last ?d "abcdef")))
  (should (equal 5 (bash-completion--find-last ?f "abcdef")))
  (should (equal 9 (bash-completion--find-last ?d "abcdefabcdef"))))

(defun bash-completion-test-send (buffer-content)
  "Run `bash-completion-send' on BUFFER-CONTENT.
Return (const return-value new-buffer-content)"
  (let ((process 'process)
        (bash-completion-use-separate-processes t))
    (cl-letf (((symbol-function 'process-buffer)
               (lambda (process)
                 (unless (eq process 'process)
                   (error "unexpected: %s" process))
                 (current-buffer)))
              ((symbol-function 'process-send-string)
               (lambda (process command)
                 (unless (eq process 'process)
                   (error "unexpected process: %s" process))
                 (unless (equal "cmd\n" command)
                   (error "unexpected command: %s" command))))
              ((symbol-function 'accept-process-output)
               (lambda (process timeout &optional millisec just-this-one)
                 (unless (eq process 'process)
                   (error "unexpected process: %s" process))
                 (unless (= timeout 3.14)
                   (error "unexpected timeout: %s" timeout))
                 (insert buffer-content)
                 t)))
      (bash-completion-test-with-buffer
       ""
       (cons
        (bash-completion-send "cmd" 'process 3.14)
        (buffer-string))))))

(ert-deftest bash-completion-send-test ()
  (should (equal
	   (cons 0 "line1\nline2\n")
	   (bash-completion-test-send "line1\nline2\n==emacs==ret=0==.")))

  ;; command failed"
  (should (equal
	   (cons 1 "line1\nline2\n")
	   (bash-completion-test-send "line1\nline2\n==emacs==ret=1==.")))

  ;; wrapped function returned 124"
  (should (equal
	   (cons 124 "line1\nline2\n")
	   (bash-completion-test-send
	    (concat "line1\nli\e\ewrapped-status=124\e\e\nne2\n==emacs==ret=0==.")))))

(ert-deftest bash-completion-cd-command-prefix-test ()
  ;; no current dir
  (should (equal ""
		 (let ((default-directory nil))
		   (bash-completion-cd-command-prefix))))

  ;; current dir
  (should (equal "cd &>/dev/null /tmp/x && "
		 (let ((default-directory "/tmp/x"))
		   (bash-completion-cd-command-prefix))))

  ;; expand tilde
  (should (equal
	   (concat "cd &>/dev/null " (expand-file-name "~/x") " && ")
	   (let ((default-directory "~/x"))
	     (bash-completion-cd-command-prefix)))))

(ert-deftest bash-completion-starts-with-test ()
  (should (equal nil (bash-completion-starts-with "" "hello ")))
  (should (equal t (bash-completion-starts-with "hello world" "hello ")))
  (should (equal nil (bash-completion-starts-with "hello world" "hullo ")))
  (should (equal t (bash-completion-starts-with "hello" ""))))

(ert-deftest bash-completion-last-wordbreak-split-test ()
  (let ((wordbreaks "@><=;|&(:"))
    (should (equal '("a:b:c:d:" "e" ?:)
                   (bash-completion-last-wordbreak-split "a:b:c:d:e" wordbreaks)))
    (should (equal '("hello=" "world" ?=)
                   (bash-completion-last-wordbreak-split "hello=world" wordbreaks)))
    (should (equal '("hello>" "world" ?>)
                   (bash-completion-last-wordbreak-split "hello>world" wordbreaks)))
    (should (equal '(">" "world" ?>)
                   (bash-completion-last-wordbreak-split ">world" wordbreaks)))
    (should (equal '("" "hello" ?\0)
                   (bash-completion-last-wordbreak-split "hello" wordbreaks)))))

(ert-deftest bash-completion-before-last-wordbreak-test ()
  (let ((wordbreaks "@><=;|&(:"))
    (should (equal "a:b:c:d:"
                   (bash-completion-before-last-wordbreak "a:b:c:d:e" wordbreaks)))
    (should (equal "hello="
                   (bash-completion-before-last-wordbreak "hello=world" wordbreaks)))
    (should (equal "hello>"
                   (bash-completion-before-last-wordbreak "hello>world" wordbreaks)))
    (should (equal "" (bash-completion-before-last-wordbreak "hello" wordbreaks)))))

(ert-deftest bash-completion-fix-test ()
  ;; escape rest
  (should (equal "a\\ bc\\ d\\ e"
		 (bash-completion-fix
                  "a\\ bc d e"
                  (bash-completion--make
                   :cword 1
                   :stub "a\\ b"
                   :unparsed-stub "a\\ b"
                   :wordbreaks "")
                  nil)))
                  

  ;; recover original escaping
  (should (equal "a' 'bc\\ d\\ e"
		 (bash-completion-fix
                  "a\\ bc d e"
                  (bash-completion--make
                   :cword 1
                   :stub "a\\ b"
                   :unparsed-stub "a' 'b"
                   :wordbreaks "")
                  nil)))

  ;; do not escape final space
  (should (equal "ab "
                 (bash-completion-fix
                  "ab "
                  (bash-completion--make
                   :cword 1
                   :stub "a"
                   :unparsed-stub "a"
                   :wordbreaks "")
                  nil)))

  ;; remove final space with option nospace
  (should (equal "ab"
                 (bash-completion-fix
                  "ab "
                  (bash-completion--make
                   :cword 1
                   :stub "a"
                   :unparsed-stub "a"
                   :wordbreaks ""
                   :compgen-args '("-o" "nospace"))
                  nil)))

  ;; match after wordbreak and escape
  (should (equal "a:b:c:hello\\ world"
		 (bash-completion-fix
                  "hello world"
                  (bash-completion--make
                   :cword 1
                   :stub "a:b:c:he"
                   :unparsed-stub "a:b:c:he"
                   :wordbreaks "@><=;|&(:")
                  nil)))

  ;; just replace
  (should (equal "something\\ else"
		 (bash-completion-fix
                  "something else"
                  (bash-completion--make
                   :cword 1
                   :stub "something"
                   :unparsed-stub "something"
                   :wordbreaks "")
                  nil)))

  ;; append a space for initial command that is not a directory
  (let ((bash-completion-nospace nil))
    (should
     (equal "somecmd "
            (bash-completion-fix
             "somecmd"
             (bash-completion--make
              :cword 0
              :stub "some"
              :unparsed-stub "some"
              :wordbreaks "")
             'single))))

  ;; ... but not if nospace option is set for the function
  (should (equal "somecmd"
                 (bash-completion-fix
                  "somecmd"
                  (bash-completion--make
                   :cword 0
                   :stub "some"
                   :unparsed-stub "some"
                   :wordbreaks ""
                   :compgen-args '("-o" "nospace"))
                  nil)))

  ;; ... or globally
  (let ((bash-completion-nospace t))
    (should (equal "somecmd"
                   (bash-completion-fix
                    "somecmd"
                    (bash-completion--make
                     :cword 0
                     :stub "some"
                     :unparsed-stub "some"
                     :wordbreaks "")
                    nil))))

  ;; append a space for a single completion
  (let ((bash-completion-nospace nil))
    (should (equal "somecmd "
                   (bash-completion-fix
                    "somecmd"
                    (bash-completion--make
                     :cword 0
                     :stub "some"
                     :unparsed-stub "some"
                     :wordbreaks "")
                    'single))))

  ;; but only for a single completion
  (let ((bash-completion-nospace nil))
    (should
     (equal "somecmd"
            (bash-completion-fix
             "somecmd"
             (bash-completion--make
              :cword 0
              :stub "some"
              :unparsed-stub "some"
              :wordbreaks "")
             nil))))

  ;; subset of the prefix"
  (should (equal "Dexter"
		 (bash-completion-fix
                  "Dexter"
                  (bash-completion--make
                   :cword 1
                   :stub "Dexter'"
                   :unparsed-stub "Dexter'"
                   :wordbreaks "")
                  nil))))

(ert-deftest bash-completion-extract-candidates-test ()
  (let ((bash-completion-nospace nil))
    (should
     (equal
      '("hello\\ world" "hello ")
      (bash-completion-test-with-buffer
       "hello world\nhello \n\n"
       (bash-completion-extract-candidates
        (bash-completion--make :stub "hello"
                               :unparsed-stub "hello"
                               :wordbreaks ""
                               :cword 1)
        (current-buffer)))))
    (should
     (equal
      '("hello" "hellish" "hellow")
      (bash-completion-test-with-buffer
       "hello\nhellish\nhello\nhellow\n"
       (bash-completion-extract-candidates
        (bash-completion--make :stub "hell"
                               :unparsed-stub "hell"
                               :wordbreaks ""
                               :cword 1)
        (current-buffer)))))))

(ert-deftest bash-completion-extract-candidates-compopt-test ()
  (let ((bash-completion-nospace nil))
    (should
     (equal
      '("hello")
      (bash-completion-test-with-buffer
       "\e\ecompopt=-o nospace\e\e\nhello\n"
       (bash-completion-extract-candidates
        (bash-completion--make :stub "hell"
                               :unparsed-stub "hell"
                               :wordbreaks ""
                               :cword 1)
        (current-buffer)))))

    (should
     (equal
      '("hello ")
      (bash-completion-test-with-buffer
       "\e\ecompopt=+o nospace\e\e\nhello\n"
       (bash-completion-extract-candidates
        (bash-completion--make :stub "hell"
                               :unparsed-stub "hell"
                               :wordbreaks ""
                               :cword 1
                               :compgen-args '("-o" "nospace"))
        (current-buffer)))))))

(ert-deftest bash-completion-extract-candidates-ignore-compopt-test ()
  (let ((bash-completion-nospace t))
    (should
     (equal
      '("hello")
      (bash-completion-test-with-buffer
       "hello\n\e\ecompopt=+o nospace\e\e\n"
       (bash-completion-extract-candidates
        (bash-completion--make :stub "hell"
                               :unparsed-stub "hell"
                               :wordbreaks ""
                               :cword 1)
        (current-buffer)))))))

(ert-deftest bash-completion-nonsep-test ()
  (should (equal "^ \t\n\r;&|'\""
		 (bash-completion-nonsep nil "")))
  (should (equal "^ \t\n\r;&|'\":="
		 (bash-completion-nonsep nil ":=")))
  (should (equal "^ \t\n\r'"
		 (bash-completion-nonsep ?' "")))
  (should (equal "^ \t\n\r\""
		 (bash-completion-nonsep ?\" ""))))

(ert-deftest bash-completion-escape-candidate-test ()
  ;; empty string - no quote
  (should (equal ""
		 (bash-completion-escape-candidate "" nil)))

  ;; empty string - single quote
  (should (equal ""
		 (bash-completion-escape-candidate "" ?')))

  ;; empty string - no quote
  (should (equal ""
		 (bash-completion-escape-candidate "" ?\")))

  ;; no quote
  (should (equal "He\\ said\\:\\ \\\"hello\\,\\ \\'you\\'\\\""
		 (bash-completion-escape-candidate "He said: \"hello, 'you'\"" nil)))

  ;; no quote
  (should (equal "\\#hello\\#"
		 (bash-completion-escape-candidate "#hello#" nil)))

  ;; no quote
  (should (equal "\\(hello\\)"
		 (bash-completion-escape-candidate "(hello)" nil)))

  ;; no quote
  (should (equal "--hello="
		 (bash-completion-escape-candidate "--hello=" nil)))

  ;; single quote
  (should (equal "He said: \"hello, '\\''you'\\''\""
		 (bash-completion-escape-candidate "He said: \"hello, 'you'\"" ?')))

  ;; double quote
  (should (equal "He said: \\\"hello, 'you'\\\""
		 (bash-completion-escape-candidate "He said: \"hello, 'you'\"" ?\")))

  ;; double quote: specials
  (should (equal "Specials in double quotes: \\$\\`\\\""
		 (bash-completion-escape-candidate "Specials in double quotes: $`\"" ?\")))

  ;; double quote: escaped specials
  (should (equal "Slash-prefixed specials in double quotes: \\\\\\$\\\\\\`\\\\\\\""
		 (bash-completion-escape-candidate "Slash-prefixed specials in double quotes: \\$\\`\\\"" ?\")))

  ;; double quote: do not escape backslash which does not escape anything
  (should (equal "hel\\lo, \\you"
		 (bash-completion-escape-candidate "hel\\lo, \\you" ?\")))

  ;; starts with quotes or special char
  (should (equal "\\\"\\\"hello" (bash-completion-escape-candidate "\"\"hello" nil)))
  (should (equal "\\'\\'hello" (bash-completion-escape-candidate "''hello" nil)))
  (should (equal "\\#\\#hello" (bash-completion-escape-candidate "##hello" nil)))
  (should (equal "\\\"\\\"hello" (bash-completion-escape-candidate "\"\"hello" ?\")))
  (should (equal "''hello" (bash-completion-escape-candidate "''hello" ?\")))
  (should (equal "##hello" (bash-completion-escape-candidate "##hello" ?\")))
  (should (equal "\"\"hello" (bash-completion-escape-candidate "\"\"hello" ?')))
  (should (equal "'\\'''\\''hello" (bash-completion-escape-candidate "''hello" ?')))
  (should (equal "##hello" (bash-completion-escape-candidate "##hello" ?'))))

(ert-deftest bash-completion-quote-test ()
  ;; allowed
  (should (equal "abc_ABC/1-2.3"
		 (bash-completion-quote "abc_ABC/1-2.3")))

  ;; quoted
  (should (equal "'a$b'" (bash-completion-quote "a$b")))

  ;; quoted single quote
  (should (equal "'a'\\''b'" (bash-completion-quote "a'b")))

  ;; newlines must be quoted
  (should (equal "'a\nb'" (bash-completion-quote "a\nb")))
  (should (equal "'a\n'" (bash-completion-quote "a\n")))
  (should (equal "'\na'" (bash-completion-quote "\na")))
  (should (equal "'a$b\nc'" (bash-completion-quote "a$b\nc")))
  (should (equal "'a'\\''b\nc'" (bash-completion-quote "a'b\nc"))))

(defmacro --with-fake-bash-completion-send (&rest body)
  "Runs the body in an environment that fakes `bash-completion-send'.

When `bash-completion-send' is called, it pops the result from
--send-results and captures the command-line it was given into
--captured-commands.

The body is run with a test buffer as current buffer. Fill it with the command-line
before calling `bash-completion-dynamic-complete-nocomint'.
"
  `(let ((default-directory "/tmp/test")
         (bash-completion-use-separate-processes t)
         (wordbreaks "@><=;|&(:")
         (bash-completion-nospace nil))
     (let ((--process-buffer)
           (--test-buffer)
           (--send-results (list))
           (--captured-commands (list)))
       (with-temp-buffer
         (setq --process-buffer (current-buffer))
         (with-temp-buffer
           (setq --test-buffer (current-buffer))
           (cl-letf (((symbol-function 'bash-completion--get-process) (lambda () 'process))
                     ((symbol-function 'process-put)
                      (lambda (process prop value)
                        (error "unexpected: (process-put %s %s)" process prop)))
                     ((symbol-function 'process-get)
                      (lambda (process prop)
                        (cond
                         ((and (eq 'process process) (eq 'wordbreaks prop))
                          wordbreaks)
                         ((and (eq 'process process) (eq 'completion-ignore-case prop))
                          completion-ignore-case)
                         (t (error "unexpected call")))))
                     ((symbol-function 'bash-completion-buffer) (lambda () --process-buffer))
                     ((symbol-function 'process-buffer) (lambda (p) --process-buffer))
                     ((symbol-function 'bash-completion-send)
                      (lambda (commandline &optional process timeout debug-context)
                        (with-current-buffer --process-buffer
                          (delete-region (point-min) (point-max))
                          (let ((cell --send-results)
                                (found nil))
                            (while (and (not found) cell)
                              (let ((result (car cell)))
                                (setq cell (cdr cell))
                                (when (and (cdr result)
                                           (string-match-p (car result) commandline))
                                  (insert (cdr result))
                                  (setcdr result nil)
                                  (push commandline --captured-commands)
                                  (setq found t))))
                            (when (and (not found) (not (string-match-p "type -t __ebcfixdirs" commandline)))
                              (error "nothing for '%s' in --send-results (%s)"
                                     commandline --send-results)))
                          0))))
             (progn ,@body)))))))

(ert-deftest bash-completion-simple-complete-test ()
  (--with-fake-bash-completion-send
   (push '("complete -p" . "\n") --send-results)
   (push '("compgen" . "hell\nhello1\nhello2\n") --send-results)
   (insert "$ cat he")
   (should (equal
            (list 7 9 '("hell" "hello1" "hello2"))
            (bash-completion-dynamic-complete-nocomint 3 (point))))
   (should (equal "cd &>/dev/null /tmp/test && __ebcompgen -o default -- he"
                  (pop --captured-commands)))))

(ert-deftest bash-completion-simple-dynamic-table-test ()
  (--with-fake-bash-completion-send
   (push '("complete -p" . "\n") --send-results)
   (push '("compgen" . "hell\nhello1\nhello2\n") --send-results)
   (insert "$ cat he")
   (pcase-let ((`(,stub-start ,stub-end ,completions)
                (bash-completion-dynamic-complete-nocomint
                 3 (point) 'dynamic-table)))
     (should (equal 7 stub-start))
     (should (equal 9 stub-end))
     (should (equal '("hell" "hello1" "hello2")
                    (funcall completions "he" nil t))))))

(ert-deftest bash-completion-single-completion-test ()
  (--with-fake-bash-completion-send
   (push '("complete -p" . "\n") --send-results)
   (push '("compgen" . "hello\n") --send-results)
   (insert "$ cat he")
   (should (equal
            '("hello ")
            (nth 2 (bash-completion-dynamic-complete-nocomint 3 (point)))))))


(ert-deftest bash-completion-single-completion-double-quotes ()
  (--with-fake-bash-completion-send
   (push '("complete -p" . "\n") --send-results)
   (push '("compgen" . "hello\n") --send-results)
   (insert "$ cat \"he")
   (should (equal
            '("\"hello\" ")
            (nth 2 (bash-completion-dynamic-complete-nocomint 3 (point)))))))

(ert-deftest bash-completion-single-completion-single-quotes ()
  (--with-fake-bash-completion-send
   (push '("complete -p" . "\n") --send-results)
   (push '("compgen" . "hello\n") --send-results)
   (insert "$ cat 'he")
   (should (equal
            '("'hello' ")
            (nth 2 (bash-completion-dynamic-complete-nocomint 3 (point)))))))

(ert-deftest bash-completion-completion-with-double-quotes ()
  (--with-fake-bash-completion-send
   (push '("complete -p" . "\n") --send-results)
   (push '("compgen" . "hell\nhello\n") --send-results)
   (insert "$ cat \"he")
   (should (equal
            '("\"hell\"" "\"hello\"")
            (nth 2 (bash-completion-dynamic-complete-nocomint 3 (point)))))))

(ert-deftest bash-completion-trailing-default-completion ()
  (--with-fake-bash-completion-send
   (push '("complete -p" . "\n") --send-results)
   (push '("compgen" . "without space\nwith space \nwith slash/\n") --send-results)
   (insert "$ ls with")
   (let ((bash-completion-nospace nil))
     (should (equal
              '("without\\ space" "with\\ space " "with\\ slash/")
              (nth 2 (bash-completion-dynamic-complete-nocomint 3 (point))))))))

(ert-deftest bash-completion-trailing-default-completion-nospace ()
  (--with-fake-bash-completion-send
   (push '("complete -p" . "\n") --send-results)
   (push '("compgen" . "without space\nwith space \nwith slash/\n") --send-results)
   (insert "$ ls with")
   (let ((bash-completion-nospace t))
     (should (equal
              '("without\\ space" "with\\ space" "with\\ slash/")
              (nth 2 (bash-completion-dynamic-complete-nocomint 3 (point))))))))

(ert-deftest bash-completion-trailing-custom-completion ()
  (--with-fake-bash-completion-send
   (push '("complete -p" . "complete -compgen -args ls\n") --send-results)
   (push '("compgen -compgen -args" . "without space\nwith space \nwith slash/\n") --send-results)
   (insert "$ ls with")
   (let ((bash-completion-nospace nil))
     (should (equal
              '("without\\ space" "with\\ space " "with\\ slash/")
              (nth 2 (bash-completion-dynamic-complete-nocomint 3 (point))))))))

(ert-deftest bash-completion-trailing-custom-completion-nospace ()
  (--with-fake-bash-completion-send
   (push '("complete -p" . "complete -compgen -args ls\n") --send-results)
   (push '("compgen -compgen -args" . "without space\nwith space \nwith slash/\n") --send-results)
   (insert "$ ls with")
   (let ((bash-completion-nospace t))
     (should (equal
              '("without\\ space" "with\\ space" "with\\ slash/")
              (nth 2 (bash-completion-dynamic-complete-nocomint 3 (point))))))))

(ert-deftest bash-completion-trailing-custom-flag-completion ()
  (--with-fake-bash-completion-send
   (push '("complete -p" . "complete -compgen -args ls\n") --send-results)
   (push '("compgen -compgen -args" . "--color\n--color=\n") --send-results)
   (insert "$ ls --c")
   (let ((bash-completion-nospace nil))
     (should (equal
              '("--color" "--color=")
              (nth 2 (bash-completion-dynamic-complete-nocomint 3 (point))))))))

(ert-deftest bash-completion-complete-dir-with-spaces-test ()
  (--with-fake-bash-completion-send
   (push '("complete -p" . "\n") --send-results)
   (push '("compgen" . "/tmp/test/Documents/\n") --send-results)
   (push '("compgen" . "Documents/\n") --send-results)
   (insert "$ cat Doc")
   (should (equal
            '(7 10 ("Documents/"))
            (bash-completion-dynamic-complete-nocomint 3 (point))))
   (insert "uments/")
   (push '("complete -p" . "\n") --send-results)
   (push '("compgen" . "Documents/Modes d'emplois/\n") --send-results)
   (should (equal
            '("Documents/Modes\\ d\\'emplois/")
            (nth 2 (bash-completion-dynamic-complete-nocomint 3 (point)))))
   (insert "Modes\\ d\\'emplois/")
   (push '("complete -p" . "\n") --send-results)
   (push '("compgen" . "Documents/Modes d'emplois/KAR 1.pdf\nDocuments/Modes d'emplois/KAR 2.pdf\n") --send-results)
   (should (equal
            '("Documents/Modes\\ d\\'emplois/KAR\\ 1.pdf"
              "Documents/Modes\\ d\\'emplois/KAR\\ 2.pdf")
            (nth 2(bash-completion-dynamic-complete-nocomint 3 (point)))))
   (should (equal
            (concat
             "cd &>/dev/null /tmp/test && "
             "__ebcompgen -o default -- 'Documents/Modes d'\\''emplois/'")
            (pop --captured-commands)))))

(ert-deftest bash-completion-complete-single-quoted-dir ()
  (--with-fake-bash-completion-send
   (push '("complete -p" . "\n") --send-results)
   (push '("compgen" . "/tmp/test/Documents/\n") --send-results)
   (push '("compgen" . "Documents/\n") --send-results)
   (insert "$ cat 'Doc")
   (should (equal
            '(7 11 ("'Documents/"))
            (bash-completion-dynamic-complete-nocomint 3 (point))))
   (insert "uments/")
   (push '("complete -p" . "\n") --send-results)
   (push '("compgen" . "Documents/Modes d'emplois/\n") --send-results)
   (should (equal
            '("'Documents/Modes d'\\''emplois/")
            (nth 2(bash-completion-dynamic-complete-nocomint 3 (point)))))
   (insert "Modes d'\\''emplois/")
   (push '("complete -p" . "\n") --send-results)
   (push '("compgen" . "Documents/Modes d'emplois/KAR 1.pdf\nDocuments/Modes d'emplois/KAR 2.pdf\n") --send-results)
   (should (equal
            '("'Documents/Modes d'\\''emplois/KAR 1.pdf'"
              "'Documents/Modes d'\\''emplois/KAR 2.pdf'")
            (nth 2 (bash-completion-dynamic-complete-nocomint 3 (point)))))))

(ert-deftest bash-completion-complete-command-with-dir ()
  (--with-fake-bash-completion-send
   (push '("compgen" . "bin/\nbind\n") --send-results)
   (insert "$ b")
   (should (equal
            '("bin/" "bind")
            (nth 2 (bash-completion-dynamic-complete-nocomint 3 (point)))))
   (should (equal (concat "cd &>/dev/null /tmp/test && "
                          "__ebcompgen -b -c -a -A function -- b")
                  (pop --captured-commands)))))

(ert-deftest bash-completion-complete-command-with-space ()
  (--with-fake-bash-completion-send
   (push '("compgen" . "some command\n") --send-results)
   (insert "$ some\\ c")
   (should (equal
            '("some\\ command ")
            (nth 2 (bash-completion-dynamic-complete-nocomint 3 (point)))))
   (should (equal (concat "cd &>/dev/null /tmp/test && "
                          "__ebcompgen -b -c -a -A function -- 'some c'")
                  (pop --captured-commands)))))

(ert-deftest bash-completion-failed-completion ()
  (--with-fake-bash-completion-send
   (push '("complete -p" . "\n") --send-results)
   (push '("compgen" . "\nbad\n") --send-results)
   (push '("compgen" . "") --send-results)
   (insert "$ ls --")
   (should
    (null (nth 2 (bash-completion-dynamic-complete-nocomint 3 (point)))))))

(ert-deftest bash-completion-wordbreak-completion ()
  (--with-fake-bash-completion-send
   (push '("complete -p" . "\n") --send-results)
   (push '("compgen" . "./binary\n./bind\n./bin/\n") --send-results)
   (insert "$ export PATH=$PATH:./b")
   (should
    (equal '(21 24 ("./binary" "./bind" "./bin/"))
           (bash-completion-dynamic-complete-nocomint 3 (point))))))

(ert-deftest bash-completion-single-wordbreak-completion ()
  (--with-fake-bash-completion-send
   (push '("complete -p" . "\n") --send-results)
   (push '("compgen" . "./world\n") --send-results)
   (insert "$ set a=./hello:./w")
   (should
    (equal '(17 20 ("./world "))
           (bash-completion-dynamic-complete-nocomint 3 (point))))))

(ert-deftest bash-completion-single-custom-completion ()
  (--with-fake-bash-completion-send
   (push '("complete -p" . "complete -compgen -args ls\n") --send-results)
   (push '("compgen -compgen -args" . "--escape\n") --send-results)
   (insert "$ ls --esc")
   (let ((bash-completion-nospace nil))
     (should (equal
              '("--escape ")
              (nth 2 (bash-completion-dynamic-complete-nocomint 3 (point))))))))

(ert-deftest bash-completion-single-custom-completion-with-wordbreak-end ()
  (--with-fake-bash-completion-send
   (push '("complete -p" . "complete -compgen -args ls\n") --send-results)
   (push '("compgen -compgen -args" . "--color=\n") --send-results)
   (insert "$ ls --col")
   (let ((bash-completion-nospace nil))
     (should (equal
              '("--color=")
              (nth 2 (bash-completion-dynamic-complete-nocomint 3 (point))))))))

(ert-deftest bash-completion-single-custom-completion-as-directory-explicit ()
  (--with-fake-bash-completion-send
   (push '("complete -p" . "complete -compgen -args ls\n") --send-results)
   (push '("compgen -compgen -args" . "somedir/\n") --send-results)
   (insert "$ ls some")
   (let ((bash-completion-nospace nil))
     (should (equal
              '("somedir/")
              (nth 2 (bash-completion-dynamic-complete-nocomint 3 (point))))))))

(ert-deftest bash-completion-single-custom-completion-as-directory-with-option ()
  (--with-fake-bash-completion-send
   (push '("complete -p" . "complete -compgen -args -o filenames ls\n") --send-results)
   ;; note that adding a / after a completion is not always the right thing
   ;; to do. See github issue #19.
   (push '("compgen -compgen -args -o filenames" . "somedir/\n") --send-results)
   (insert "$ ls some")
   (let ((bash-completion-nospace nil))
     (should (equal
              '("somedir/")
              (nth 2 (bash-completion-dynamic-complete-nocomint 3 (point))))))))

(ert-deftest bash-completion--get-compgen-option ()
  (should (equal nil
                 (bash-completion--get-compgen-option
                  '("-F" "boo" "-o" "filenames" "-a" "-o" "default")
                  "nospace")))
  (should (equal 'set
                 (bash-completion--get-compgen-option
                  '("-F" "boo" "-o" "filenames" "-a" "-o" "default")
                  "filenames")))
  (should (equal 'set
                 (bash-completion--get-compgen-option
                  '("-F" "boo" "-o" "filenames" "-a" "-o" "default")
                  "default")))
  (should (equal 'unset
                 (bash-completion--get-compgen-option
                  '("-F" "boo" "+o" "nospace" "-o" "default")
                  "nospace")))
  (should (equal 'set
                 (bash-completion--get-compgen-option
                  '("+o" "nospace" "-o" "nospace")
                  "nospace")))
  (should (equal nil (bash-completion--get-compgen-option
                      '("-o") "any")))
  (should (equal nil (bash-completion--get-compgen-option '() "any"))))

(ert-deftest bash-completion--parse-side-channel-data ()
  (bash-completion-test-with-buffer
   "test\ntest\e\ename=value\e\e\n\ntest"
   (should (equal
            "value"
            (bash-completion--parse-side-channel-data "name")))
   (should (equal "test\ntest\ntest" (buffer-string))))
  ;; leave other data alone
  (bash-completion-test-with-buffer
   "test\ntest\e\eothername=value\e\e\n\ntest"
   (should (null (bash-completion--parse-side-channel-data "name")))
   (should (equal "test\ntest\e\eothername=value\e\e\n\ntest" (buffer-string))))
  ;; name can contain chars special for regexps
  (bash-completion-test-with-buffer 
   "\e\ename*=value\e\e\ntest"
   (should (equal "value" (bash-completion--parse-side-channel-data "name*")))
   (should (equal "test" (buffer-string)))))

;;; bash-completion_test.el ends here
