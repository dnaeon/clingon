;; Copyright (c) 2021 Marin Atanasov Nikolov <dnaeon@gmail.com>
;; All rights reserved.
;;
;; Redistribution and use in source and binary forms, with or without
;; modification, are permitted provided that the following conditions
;; are met:
;;
;;  1. Redistributions of source code must retain the above copyright
;;     notice, this list of conditions and the following disclaimer
;;     in this position and unchanged.
;;  2. Redistributions in binary form must reproduce the above copyright
;;     notice, this list of conditions and the following disclaimer in the
;;     documentation and/or other materials provided with the distribution.
;;
;; THIS SOFTWARE IS PROVIDED BY THE AUTHOR(S) ``AS IS'' AND ANY EXPRESS OR
;; IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES
;; OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED.
;; IN NO EVENT SHALL THE AUTHOR(S) BE LIABLE FOR ANY DIRECT, INDIRECT,
;; INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT
;; NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
;; DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
;; THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
;; (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF
;; THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.

(in-package :clingon.test)

(defun foo/options ()
  "Creates some sample options"
  (list
   (clingon:make-option :boolean/true
                        :short-name #\a
                        :long-name "a-option"
                        :description "option a"
                        :key :a)
   (clingon:make-option :boolean/true
                        :short-name #\b
                        :long-name "b-option"
                        :description "option b"
                        :key :b)
   (clingon:make-option :boolean/true
                        :long-name "lonely-long-option"
                        :description "no short option defined here"
                        :key :x)
   (clingon:make-option :boolean/true
                        :hidden t
                        :long-name "hidden-option"
                        :description "a hidden option"
                        :key :hidden-flag)))

(defun foo/command ()
  "A sample command with options"
  (clingon:make-command :name "foo"
                        :description "foo command"
                        :options (foo/options)))

(defun make-duplicate-options ()
  "Returns a list of options which contain duplicates"
  (list
   (clingon:make-option :generic
                        :short-name #\a
                        :description "option a"
                        :key :a)
   (clingon:make-option :generic
                        :short-name #\a ;; <- duplicate short option
                        :description "option b"
                        :key :b)))

(deftest initialize-command-instance
  (testing "ensure parent is set"
    (let* ((child (clingon:make-command :name "child"
                                        :description "child command"))
           (parent (clingon:make-command :name "parent"
                                         :description "parent command"
                                         :sub-commands (list child))))
      (ok (equal (clingon:command-parent child) parent) "parent command matches"))))

(deftest initialize-command
  (testing "ensure command arguments are nil"
    (let ((c (clingon:make-command :name "foo"
                                   :description "foo command")))
      (setf (clingon:command-arguments c) '(1 2 3))
      (clingon:initialize-command c)
      (ok (equal (clingon:command-arguments c) nil) "free arguments are nil upon initialization"))))

(deftest finalize-command
  (testing "args to parse are nil"
    (let ((c (clingon:make-command :name "foo"
                                   :description "foo command")))
      (setf (clingon:command-arguments c) '(1 2 3))
      (clingon:initialize-command c)
      (clingon:finalize-command c)
      (ok (equal (clingon.command:command-args-to-parse c) nil) "no more args to parse"))))

(deftest find-option
  (testing "short option"
    (let ((c (foo/command)))
      (ok (clingon:find-option :short c #\a) "short option found")))
  (testing "find long option"
    (let ((c (foo/command)))
      (ok (clingon:find-option :long c "b-option") "long option found")))
  (testing "missing option"
    (let ((c (foo/command)))
      (ng (clingon:find-option :short c #\x) "missing short option")
      (ng (clingon:find-option :long c "missing-option") "missing long option"))))

(deftest ensure-unique-options
  (testing "ensure no duplicates"
    (let ((c (clingon:make-command :name "foo"
                                   :description "command with duplicate options"
                                   :options (make-duplicate-options))))
      (ok (signals (clingon:validate-top-level-command c) 'clingon:duplicate-options)
          "signals on duplicate options"))))

(deftest ensure-unique-sub-commands
  (testing "ensure no duplicate sub commands"
    (let* ((foo (clingon:make-command :name "foo" :description "foo command"))
           (bar (clingon:make-command :name "foo" :description "bar command")) ;; <- duplicate name
           (top-level (clingon:make-command :name "top-level"
                                            :description "top-level command"
                                            :sub-commands (list foo bar))))
      (ok (signals (clingon:validate-top-level-command top-level) 'clingon:duplicate-commands)
          "signals on duplicate sub-commands")))

  (testing "ensure no duplicate sub commands with aliases"
    (let* ((foo (clingon:make-command :name "foo" :description "foo command" :aliases '("foo-1")))
           (bar (clingon:make-command :name "bar" :description "bar command" :aliases '("bar-1" "foo-1"))) ;; <- duplicate alias
           (top-level (clingon:make-command :name "top-level"
                                            :description "top-level command"
                                            :sub-commands (list foo bar))))
      (ok (signals (clingon:validate-top-level-command top-level) 'clingon:duplicate-commands)
          "signals on duplicate sub-commands aliases"))))

(deftest command-relationships
  (testing "verify command lineage"
    (let* ((c3 (clingon:make-command :name "c3"
                                     :description "c3 command"))
           (c2 (clingon:make-command :name "c2"
                                     :description "c2 command"
                                     :sub-commands (list c3)))
           (c1 (clingon:make-command :name "c1"
                                     :description "c1 command"
                                     :sub-commands (list c2)))
           (top-level (clingon:make-command :name "top-level"
                                            :description "top-level command"
                                            :sub-commands (list c1))))
      (let ((lineage (clingon:command-lineage c3)))
        (ok (equal (list c3 c2 c1 top-level) lineage) "lineage matches")
        (ok (equal t (clingon:command-is-top-level-p top-level))
            "top-level command matches")
        (ok (equal nil (clingon:command-is-top-level-p c1))
            "c1 is not a top-level command")
        (ok (equal nil (clingon:command-is-top-level-p c2))
            "c2 is not a top-level command")
        (ok (equal nil (clingon:command-is-top-level-p c3))
            "c3 is not a top-level command"))))

  (testing "circular dependencies"
    (let* ((c3 (clingon:make-command :name "c3"
                                     :description "c3 command"))
           (c2 (clingon:make-command :name "c2"
                                     :description "c2 command"
                                     :sub-commands (list c3)))
           (c1 (clingon:make-command :name "c1"
                                     :description "c1 command"
                                     :sub-commands (list c2)))
           (top-level (clingon:make-command :name "top-level"
                                            :description "top-level command"
                                            :sub-commands (list c1))))
      ;; Create a circular dependency between top-level and c3
      (setf (clingon:command-parent top-level) c3)
      (ok (signals (clingon:command-lineage c3) 'clingon:circular-dependency)
          "signals on circular dependencies")))

  (testing "verify full path to command"
    (let* ((c3 (clingon:make-command :name "c3"
                                     :description "c3 command"))
           (c2 (clingon:make-command :name "c2"
                                     :description "c2 command"
                                     :sub-commands (list c3)))
           (c1 (clingon:make-command :name "c1"
                                     :description "c1 command"
                                     :sub-commands (list c2)))
           (top-level (clingon:make-command :name "top-level"
                                            :description "top-level command"
                                            :sub-commands (list c1)))
           (full-path (clingon:command-full-path c3)))
      (declare (ignore top-level))
      (ok (equal '("top-level" "c1" "c2" "c3") full-path)
          "full path matches")))

  (testing "find sub-commands"
    (let* ((foo (clingon:make-command :name "foo"
                                      :aliases '("foo-1" "foo-2")
                                      :description "foo command"))
           (bar (clingon:make-command :name "bar"
                                      :aliases '("bar-1" "bar-2")
                                      :description "bar command"))
           (top-level (clingon:make-command :name "top-level"
                                            :description "top-level command"
                                            :sub-commands (list foo bar))))
      (ok (equal foo (clingon:find-sub-command top-level "foo"))
          "find existing command \"foo\"")
      (ok (equal foo (clingon:find-sub-command top-level "foo-1"))
          "find foo-1 alias")
      (ok (equal foo (clingon:find-sub-command top-level "foo-2"))
          "find foo-2 alias")
      (ok (equal bar (clingon:find-sub-command top-level "bar"))
          "find existing command \"bar\"")
      (ok (equal bar (clingon:find-sub-command top-level "bar-1"))
          "find bar-1 alias")
      (ok (equal bar (clingon:find-sub-command top-level "bar-2"))
          "find bar-2 alias")
      (ok (equal nil (clingon:find-sub-command top-level "INVALID"))
          "returns nil on missing command")))

  (testing "walk commands tree"
    (let* ((c3 (clingon:make-command :name "c3"
                                     :description "c3 command"))
           (c2 (clingon:make-command :name "c2"
                                     :description "c2 command"
                                     :sub-commands (list c3)))
           (c1 (clingon:make-command :name "c1"
                                     :description "c1 command"
                                     :sub-commands (list c2)))
           (top-level (clingon:make-command :name "top-level"
                                            :description "top-level command"
                                            :sub-commands (list c1)))
           (result nil))
      (clingon:with-command-tree (node top-level)
        (push node result))
      (setf result (nreverse result))
      (ok (equal '("top-level" "c1" "c2" "c3") (mapcar #'clingon:command-name result))
          "walked nodes match")))

  (testing "walk does not mutate sub-commands (issue #45)"
    ;; Regression test: walking a tree with siblings must not corrupt the
    ;; sub-commands slot of any node.  Before the fix, nconc in the walk
    ;; function destructively appended sibling nodes into a child's
    ;; sub-commands list.
    (let* ((e (clingon:make-command :name "e" :description "e command"))
           (f (clingon:make-command :name "f" :description "f command"))
           (g (clingon:make-command :name "g" :description "g command"))
           (d (clingon:make-command :name "d" :description "d command"
                                    :sub-commands (list e f g)))
           (b (clingon:make-command :name "b" :description "b command"))
           (c (clingon:make-command :name "c" :description "c command"))
           (a (clingon:make-command :name "a" :description "a command"
                                    :sub-commands (list d b c)))
           (result nil))
      (clingon:with-command-tree (node a)
        (push node result))
      (setf result (nreverse result))
      (ok (equal '("a" "d" "e" "f" "g" "b" "c") (mapcar #'clingon:command-name result))
          "walked nodes match")
      (ok (equal '("e" "f" "g") (mapcar #'clingon:command-name (clingon:command-sub-commands d)))
          "sub-commands of d are not mutated"))))

(deftest command-suggestions
  (testing "signals unknown-command with a near-match suggestion"
    (let* ((copy (clingon:make-command :name "copy"
                                       :aliases '("cp")
                                       :description "copy command"))
           (greet (clingon:make-command :name "greet"
                                        :description "greet command"))
           (top-level (clingon:make-command :name "top-level"
                                            :description "top-level command"
                                            :sub-commands (list copy greet))))
      (ok (signals (clingon:parse-command-line top-level (list "cpy"))
                   'clingon:unknown-command)
          "signals on a near-match unknown command")
      (handler-case (clingon:parse-command-line top-level (list "cpy"))
        (clingon:unknown-command (c)
          (ok (string= "cpy" (clingon:unknown-command-name c))
              "condition carries the unknown token")
          (ok (member "copy" (clingon:unknown-command-suggestions c) :test #'string=)
              "suggestions include the near-match command name")))))

  (testing "aliases are eligible suggestions"
    (let* ((copy (clingon:make-command :name "copy"
                                       :aliases '("cp")
                                       :description "copy command"))
           (top-level (clingon:make-command :name "top-level"
                                            :description "top-level command"
                                            :sub-commands (list copy))))
      ;; "xp" is within distance 1 of the alias "cp" but distance 3 from "copy"
      (handler-case (clingon:parse-command-line top-level (list "xp"))
        (clingon:unknown-command (c)
          (ok (member "cp" (clingon:unknown-command-suggestions c) :test #'string=)
              "an alias surfaces as a suggestion")))))

  (testing "all candidates tied at the minimum distance are returned"
    (let* ((c1 (clingon:make-command :name "fooa" :description "x"))
           (c2 (clingon:make-command :name "foob" :description "x"))
           (c3 (clingon:make-command :name "xfoo" :description "x"))
           (c4 (clingon:make-command :name "barbar" :description "x"))
           (top-level (clingon:make-command :name "top-level"
                                            :description "top-level command"
                                            :sub-commands (list c1 c2 c3 c4))))
      ;; token "foo": fooa/foob/xfoo are each one insertion away (distance 1),
      ;; barbar is far. All three minimum-distance candidates are returned,
      ;; ordered alphabetically.
      (handler-case (clingon:parse-command-line top-level (list "foo"))
        (clingon:unknown-command (c)
          (ok (equal '("fooa" "foob" "xfoo")
                     (clingon:unknown-command-suggestions c))
              "all minimum-distance candidates returned, alphabetical")))))

  (testing "a clear closer match wins over a looser one"
    ;; Only the closest tier is returned; a looser candidate is dropped even
    ;; when it is within the overall floor.
    (let* ((copy (clingon:make-command :name "copy"
                                       :aliases '("cp")
                                       :description "copy command"))
           (greet (clingon:make-command :name "greet"
                                        :aliases '("hey")
                                        :description "greet command"))
           (top-level (clingon:make-command :name "top-level"
                                            :description "top-level command"
                                            :sub-commands (list copy greet))))
      ;; "cpy": copy=1 (one insertion) is the sole minimum; cp=3 and hey=4
      ;; are looser, so only copy is suggested.
      (handler-case (clingon:parse-command-line top-level (list "cpy"))
        (clingon:unknown-command (c)
          (ok (equal '("copy") (clingon:unknown-command-suggestions c))
              "only the closest candidate (copy) survives")))))

  (testing "no close match preserves free-argument behavior"
    ;; When nothing is close, an unknown first token falls through to the
    ;; existing free-argument behavior rather than signalling -- preserving
    ;; programs that accept free arguments at a command with sub-commands.
    (let* ((copy (clingon:make-command :name "copy" :description "copy command"))
           (top-level (clingon:make-command :name "top-level"
                                            :description "top-level command"
                                            :sub-commands (list copy))))
      (ok (not (signals (clingon:parse-command-line top-level (list "zzzzzzz"))
                        'clingon:unknown-command))
          "does not signal when nothing is close")
      (let ((cmd (clingon:parse-command-line top-level (list "zzzzzzz"))))
        (ok (equal '("zzzzzzz") (clingon:command-arguments cmd))
            "unknown far token lands in command-arguments"))))

  (testing "hints disabled preserves free-argument behavior"
    (let* ((copy (clingon:make-command :name "copy" :description "copy command"))
           (top-level (clingon:make-command :name "top-level"
                                            :description "top-level command"
                                            :hints nil
                                            :sub-commands (list copy))))
      (ok (not (signals (clingon:parse-command-line top-level (list "cpy"))
                        'clingon:unknown-command))
          "does not signal when hints are disabled")
      (let ((cmd (clingon:parse-command-line top-level (list "cpy"))))
        (ok (equal '("cpy") (clingon:command-arguments cmd))
            "near token lands in command-arguments when hints disabled"))))

  (testing "command without sub-commands never signals"
    (let ((top-level (clingon:make-command :name "top-level"
                                           :description "top-level command")))
      (ok (not (signals (clingon:parse-command-line top-level (list "cpy"))
                        'clingon:unknown-command))
          "no sub-commands means no suggestions")
      (let ((cmd (clingon:parse-command-line top-level (list "cpy"))))
        (ok (equal '("cpy") (clingon:command-arguments cmd))
            "token is a plain free argument"))))

  (testing "a declared named positional suppresses suggestions"
    ;; A command that both has sub-commands and declares an unset named
    ;; positional has opted into consuming the first token as data, so a
    ;; near-miss is bound to the positional instead of being reported as an
    ;; unknown command (matching how cobra resolves this shape).
    (let* ((status (clingon:make-command :name "status"
                                         :description "status command"
                                         :handler (lambda (c) (declare (ignore c)))))
           (top-level (clingon:make-command
                       :name "top-level"
                       :description "top-level command"
                       :arguments (list (clingon:make-argument
                                         :name "file"
                                         :description "a file"
                                         :key :file))
                       :sub-commands (list status)
                       :handler (lambda (c) (declare (ignore c))))))
      (ok (not (signals (clingon:parse-command-line top-level (list "statuz"))
                        'clingon:unknown-command))
          "near-miss does not signal when a named positional is declared")
      (let ((cmd (clingon:parse-command-line top-level (list "statuz"))))
        (ok (string= "statuz" (clingon:getopt cmd :file))
            "near-miss is bound to the named positional"))
      (ok (string= "status"
                   (clingon:command-name (clingon:parse-command-line top-level (list "status"))))
          "an exact sub-command name still dispatches")))

  (testing "exact name and alias still dispatch"
    (let* ((copy (clingon:make-command :name "copy"
                                       :aliases '("cp")
                                       :description "copy command"
                                       :handler (lambda (c) (declare (ignore c)))))
           (top-level (clingon:make-command :name "top-level"
                                            :description "top-level command"
                                            :sub-commands (list copy))))
      (ok (string= "copy"
                   (clingon:command-name (clingon:parse-command-line top-level (list "copy"))))
          "exact name dispatches")
      (ok (string= "copy"
                   (clingon:command-name (clingon:parse-command-line top-level (list "cp"))))
          "alias dispatches")))

  (testing "base-string token (as produced from argv) still matches"
    ;; Command-line arguments arrive as base-strings; the distance helper
    ;; must handle them the same as character strings.
    (let* ((copy (clingon:make-command :name "copy" :description "copy command"))
           (top-level (clingon:make-command :name "top-level"
                                            :description "top-level command"
                                            :sub-commands (list copy))))
      (ok (signals (clingon:parse-command-line top-level
                                               (list (coerce "cpy" 'base-string)))
                   'clingon:unknown-command)
          "signals for a base-string near-match token")))

  (testing "treat-as-argument restart falls back to free-argument"
    (let* ((copy (clingon:make-command :name "copy" :description "copy command"))
           (top-level (clingon:make-command :name "top-level"
                                            :description "top-level command"
                                            :sub-commands (list copy))))
      (let ((cmd (handler-bind ((clingon:unknown-command #'clingon:treat-as-argument))
                   (clingon:parse-command-line top-level (list "cpy")))))
        (ok (equal '("cpy") (clingon:command-arguments cmd))
            "restart resumes free-argument handling and parsing continues"))))

  (testing "nested dispatcher honors its own hints setting"
    (let* ((enable (clingon:make-command :name "enable" :description "enable"))
           ;; Inner dispatcher with hints disabled
           (logging (clingon:make-command :name "logging"
                                          :description "logging"
                                          :hints nil
                                          :handler (lambda (c) (declare (ignore c)))
                                          :sub-commands (list enable)))
           (top-level (clingon:make-command :name "top-level"
                                            :description "top-level command"
                                            :sub-commands (list logging))))
      ;; "enabel" is a near miss of the inner sub-command "enable", but the
      ;; inner "logging" command has hints disabled, so no condition fires.
      (ok (not (signals (clingon:parse-command-line top-level (list "logging" "enabel"))
                        'clingon:unknown-command))
          "inner command with :hints nil does not signal"))))

(deftest hidden-options
  (testing "test for hidden options"
    (let* ((c (foo/command))
           (visible-opts (clingon:visible-options c)))
      (ok (equal nil (find "hidden-option" visible-opts :key #'clingon:option-long-name :test #'string=))
          "hidden option is not present"))))

(deftest parse-options
  (testing "consume all arguments"
    (let ((c (clingon:make-command :name "top-level"
                                   :description "sample top-level command"
                                   :args-to-parse (list "--" "foo" "bar" "baz" "qux"))))
      (clingon:initialize-command c)
      (clingon:parse-option :consume-all-arguments c)
      (clingon:finalize-command c)
      (ok (equal nil (clingon:command-args-to-parse c)) "args to parse is nil")
      (ok (equal '("foo" "bar" "baz" "qux") (clingon:command-arguments c))
          "free arguments match")))

  (testing "parse free arguments"
    (let ((c (clingon:make-command :name "top-level"
                                   :description "sample top-level command"
                                   :args-to-parse (list "foo" "bar" "baz"))))
      (clingon:initialize-command c)
      ;; Parse just two arguments
      (clingon:parse-option :free-argument c)
      (clingon:parse-option :free-argument c)

      (ok (equal '("baz") (clingon:command-args-to-parse c)) "remaining args to parse match")

      ;; After finalizing the command we don't have any remaining args to parse
      (clingon:finalize-command c)
      (ok (equal nil (clingon:command-args-to-parse c)) "no more args to parse")
      (ok (equal '("foo" "bar") (clingon:command-arguments c)) "free arguments match")))

  (testing "parse short and long options"
    (let ((c (foo/command)))
      ;; Set some args to parse
      (setf (clingon:command-args-to-parse c) '("-a" "-b" "--a-option" "--b-option" "-X" "--invalid"))
      (clingon:initialize-command c)
      (ok (equal :true (clingon:parse-option :short c)) "parse -a flag")
      (ok (equal :true (clingon:parse-option :short c)) "parse -b flag")
      (ok (equal :true (clingon:parse-option :long c)) "parse --a-option flag")
      (ok (equal :true (clingon:parse-option :long c)) "parse --b-option flag")
      (ok (signals (clingon:parse-option :short c) 'clingon:unknown-option)
          "signals on first unknown -X option")
      (ok (signals (clingon:parse-option :short c) 'clingon:unknown-option)
          "signals on second unknown --invalid option")
      (clingon:finalize-command c)))

  (testing "parse options with restarts"
    (let ((c (clingon:make-command :name "foo"  ;; <- no options defined for the command
                                   :description "foo with restarts"
                                   :args-to-parse '("-a" "--long" "-b"))))
      (clingon:initialize-command c)
      (handler-bind ((clingon:unknown-option #'clingon:treat-as-argument))
        (clingon:parse-option :short c)
        (clingon:parse-option :long c)
        (clingon:parse-option :short c))
      (clingon:finalize-command c)
      (ok (equal '("-a" "--long" "-b") (clingon:command-arguments c))
          "treat unknowns as free arguments")

      ;; Re-initialize the command with different input
      (setf (clingon:command-args-to-parse c) '("-a" "--long" "-b"))
      (clingon:initialize-command c)
      (handler-bind ((clingon:unknown-option #'clingon:discard-option))
        (clingon:parse-option :short c)
        (clingon:parse-option :long c)
        (clingon:parse-option :short c))
      (clingon:finalize-command c)
      (ok (equal nil (clingon:command-arguments c)) "discard unknown options")))

  (testing "parse required options"
    (let ((c (clingon:make-command :name "foo"
                                   :description "foo command"
                                   :options
                                   (list
                                    (clingon:make-option :string
                                                         :short-name #\s
                                                         :long-name "string"
                                                         :description "required options"
                                                         :required t
                                                         :key :string)))))
      ;; Test short option parsing
      (setf (clingon:command-args-to-parse c) '("-s" "foo"))
      (clingon:initialize-command c)
      (clingon:parse-option :short c)
      (clingon:finalize-command c)
      (ok (string= "foo" (clingon:getopt c :string)) "short option value matches")

      ;; Test long option parsing
      (setf (clingon:command-args-to-parse c) '("--string" "bar"))
      (clingon:initialize-command c)
      (clingon:parse-option :long c)
      (clingon:finalize-command c)
      (ok (string= "bar" (clingon:getopt c :string)) "long option value matches")

      ;; Test with missing optarg for short option
      (setf (clingon:command-args-to-parse c) '("-s"))
      (clingon:initialize-command c)
      (ok (signals (clingon:parse-option :short c) 'clingon:missing-option-argument)
          "signals on missing option argument (short option)")
      (clingon:finalize-command c)

      ;; Test with missing optarg for long option
      (setf (clingon:command-args-to-parse c) '("--string"))
      (clingon:initialize-command c)
      (ok (signals (clingon:parse-option :long c) 'clingon:missing-option-argument)
          "signals on missing option argument (long option) #1")
      (clingon:finalize-command c)

      ;; Test with empty optarg for long option (--string= is valid, passes empty string)
      (setf (clingon:command-args-to-parse c) '("--string="))
      (clingon:initialize-command c)
      (clingon:parse-option :long c)
      (ok (string= "" (clingon:option-value (clingon:find-option :long c "string")))
          "empty string value accepted for long option with equals sign")
      (clingon:finalize-command c))))

(defun status/options ()
  "Creates the options for the sample `status' command"
  (list
   (clingon:make-option :boolean
                        :description "real-time updates"
                        :short-name #\r
                        :long-name "real-time"
                        :required t
                        :key :real-time)
   (clingon:make-option :string
                        :description "same option defined in all commands"
                        :long-name "same-opt"
                        :key :same-opt)))

(defun status/command ()
  "Creates the sample `status' command"
  (clingon:make-command :name "status"
                        :description "status information"
                        :options (status/options)))

(defun display/options ()
  "Returns the options for the sample `display' sub-command"
  ;; An option that acts as a switch
  (list
   (clingon:make-option :boolean/true
                        :description "enable progress reporting"
                        :short-name #\p
                        :long-name "progress"
                        :key :progress)
   (clingon:make-option :boolean/false
                        :description "disable progress reporting"
                        :short-name #\P
                        :long-name "no-progress"
                        :key :progress)
   (clingon:make-option :string
                        :description "same option defined in all commands"
                        :long-name "same-opt"
                        :key :same-opt)))

(defun display/command ()
  "Creates a sample `display' command"
  (clingon:make-command :name "display"
                        :description "displays something funny"
                        :options (display/options)
                        :sub-commands (list (status/command))))

(defun top-level/options ()
  "Returns the top-level command options"
  (list
   (clingon:make-option :counter
                        :description "how noisy we want to be"
                        :short-name #\v
                        :long-name "verbose"
                        :key :verbose)
   (clingon:make-option :string
                        :description "same option defined in all commands"
                        :long-name "same-opt"
                        :key :same-opt)
   (clingon:make-option :string
                        :description "example persistent option"
                        :long-name "persistent-opt"
                        :persistent t
                        :key :persistent-opt)))


(defun top-level/command ()
  "Our sample top-level command.
   The command we build here has the following usage spec:

  $ top-level [-v] [--same-opt=<val>] [display [--no|progress] [--same-opt=<val>] [status --real-time=[false|true] [--same-opt=<val>]]]"
  (clingon:make-command :name "top-level"
                        :description "top-level command"
                        :options (top-level/options)
                        :sub-commands (list (display/command))))

(deftest parse-command-line
  (testing "test with no arguments"
    (let* ((top-level (top-level/command))
           (c (clingon:parse-command-line top-level nil)))
      (ok (string= "top-level" (clingon:command-name c)) "matches the top-level command")
      (ok (= 0 (clingon:getopt c :verbose)) "verbose is 0")))

  (testing "test GETOPT with default values"
    (let* ((top-level (top-level/command))
           (c (clingon:parse-command-line top-level nil)))
      (ok (string= "default-value" (clingon:getopt c :unknown-opt "default-value"))
          "default value matches")))

  (testing "test GETOPT for most-specific command (opt is defined and is set)"
    (let* ((top-level (top-level/command))
           (c (clingon:parse-command-line top-level '("--same-opt=global-val" "display" "--same-opt=display-val" "status" "--real-time=false" "--same-opt=status-val"))))
      (ok (string= "status-val" (clingon:getopt c :same-opt))
          "most-specific option value matches")))

  (testing "test GETOPT for most-specific command (opt is defined, but is not set)"
    (let* ((top-level (top-level/command))
           (c (clingon:parse-command-line top-level '("--same-opt=global-val" "display" "--same-opt=display-val" "status" "--real-time=false"))))
      (ok (equal nil (clingon:getopt c :same-opt))
          "most-specific option value matches")
      (ok (string= "default-val" (clingon:getopt c :same-opt "default-val"))
          "most-specific option returns default value")))

  (testing "test GETOPT* (most-specific command option is defined, but is not set)"
    (let* ((top-level (top-level/command))
           (c (clingon:parse-command-line top-level '("--same-opt=global-val" "display" "--same-opt=display-val" "status" "--real-time=false"))))
      (ok (string= "display-val" (clingon:getopt* c :same-opt))
          "matches first parent command for which the option is defined and is set")))

  (testing "top-level command with global flag"
    (let* ((top-level (top-level/command))
           (c (clingon:parse-command-line top-level '("-vvv" "--verbose"))))
      (ok (string= "top-level" (clingon:command-name c)) "matches the top-level command")
      (ok (= 4 (clingon:getopt c :verbose)) "verbose is 4")))

  (testing "top-level command with free arguments"
    (let* ((top-level (top-level/command))
           (c (clingon:parse-command-line top-level '("-v" "foo" "bar" "baz"))))
      (ok (string= "top-level" (clingon:command-name c)) "matches the top-level command")
      (ok (= 1 (clingon:getopt c :verbose)) "verbose is 4")
      (ok (equal '("foo" "bar" "baz") (clingon:command-arguments c)) "free arguments match")))

  (testing "top-level command with free args matching sub-command name"
    (let* ((top-level (top-level/command))
           (c (clingon:parse-command-line top-level '("-v" "--" "display" "status" "-a" "-b" "-c"))))
      (ok (string= "top-level" (clingon:command-name c)) "matches the top-level command")
      (ok (= 1 (clingon:getopt c :verbose)) "verbose is 4")
      (ok (equal '("display" "status" "-a" "-b" "-c") (clingon:command-arguments c)) "free arguments match")))

  (testing "first level sub-command"
    (let* ((top-level (top-level/command))
           (c (clingon:parse-command-line top-level '("-vvv" "display" "--progress" "a" "b" "c"))))
      (ok (string= "display" (clingon:command-name c)) "matches first sub-command name")
      (ok (equal '("top-level" "display") (clingon:command-full-path c)) "command full path matches")
      (ok (= 3 (clingon:getopt c :verbose)) "global verbose option is 3")
      (ok (equal t (clingon:getopt c :progress)) "flag --progress is set")
      (ok (equal '("a" "b" "c") (clingon:command-arguments c)) "free arguments match")))

  (testing "first level sub-command option being switched on/off"
    (let* ((top-level (top-level/command))
           (c (clingon:parse-command-line top-level '("display" "--progress" "--no-progress"))))
      (ok (string= "display" (clingon:command-name c)) "matches first sub-command name")
      (ok (equal '("top-level" "display") (clingon:command-full-path c)) "command full path matches")
      (ok (equal t (clingon:opt-is-set-p c :progress)) "the --progress|--no-progress flag was set")
      (ok (equal nil (clingon:getopt c :progress)) "flag --progress is set to nil")))

  (testing "second level sub-command with missing required option"
    (let ((top-level (top-level/command)))
      (ok (signals (clingon:parse-command-line top-level '("display" "status")) 'clingon:missing-required-option-value)
          "signals on missing required option value")))

  (testing "second level sub-command with option set"
    (let* ((top-level (top-level/command))
           (c (clingon:parse-command-line top-level
                                          '("-vvv" "display" "--progress" "status" "--real-time=false"))))
      (ok (string= "status" (clingon:command-name c)) "matches second sub-command name")
      (ok (equal '("top-level" "display" "status") (clingon:command-full-path c)) "command full path matches")
      (ok (= 3 (clingon:getopt c :verbose)) "global verbose flag is 3")
      (ok (equal t (clingon:opt-is-set-p c :progress)) "flag --progress is set")
      (ok (equal t (clingon:getopt c :progress)) "flag --progress is set to t")
      (ok (equal t (clingon:opt-is-set-p c :real-time)) "flag --real-time is set")
      (ok (equal nil (clingon:getopt c :real-time)) "flag --real-time value is nil")))

  (testing "second level sub-command with free arguments"
    (let* ((top-level (top-level/command))
           (c (clingon:parse-command-line top-level
                                          '("display" "status" "--real-time=true" "a" "b" "c"))))
      (ok (string= "status" (clingon:command-name c)) "matches second sub-command name")
      (ok (equal '("top-level" "display" "status") (clingon:command-full-path c)) "command full path matches")
      (ok (= 0 (clingon:getopt c :verbose)) "global verbose flag is 0")
      (ok (equal nil (clingon:opt-is-set-p c :progress)) "flag --progress is not set")
      (ok (equal t (clingon:opt-is-set-p c :real-time)) "flag --real-time is set")
      (ok (equal t (clingon:getopt c :real-time)) "flag --real-time value is t")
      (ok (equal '("a" "b" "c") (clingon:command-arguments c)) "free arguments match")))

  (testing "test persistent option"
    (let ((top-level (top-level/command)))
      (let ((c (clingon:parse-command-line top-level '("--persistent-opt=foo"))))
        (ok (string= "foo" (clingon:getopt c :persistent-opt))
            "value matches for top-level command"))

      (let ((c (clingon:parse-command-line top-level '("--persistent-opt=foo" "display" "--persistent-opt=bar"))))
        (ok (string= "bar" (clingon:getopt c :persistent-opt))
            "value matches for first sub-command"))

      (let ((c (clingon:parse-command-line top-level '("--persistent-opt=foo" "display"))))
        (ok (equal nil (clingon:getopt c :persistent-opt))
            "value matches for first sub-command (option is not set)")
        (ok (string= "foo" (clingon:getopt* c :persistent-opt))
            "value matches for top-level (option is not set for sub-command)"))

      (let ((c (clingon:parse-command-line top-level '("--persistent-opt=foo" "display" "--persistent-opt=bar" "status" "--real-time=false" "--persistent-opt=baz"))))
        (ok (string= "baz" (clingon:getopt c :persistent-opt))
            "value matches for last sub-command (option is set)"))

      (let ((c (clingon:parse-command-line top-level '("--persistent-opt=foo" "display" "--persistent-opt=bar" "status" "--real-time=false"))))
        (ok (equal nil (clingon:getopt c :persistent-opt))
            "value matches for sub-command (option is not set)")
        (ok (string= "bar" (clingon:getopt* c :persistent-opt))
            "value matches for parent command")))))

(deftest parse-empty-long-option-value
  (testing "long option with empty value via equals sign"
    (let* ((opt (clingon:make-option :string
                                     :long-name "name"
                                     :description "name"
                                     :parameter "VALUE"
                                     :key :name))
           (cmd (clingon:make-command :name "test"
                                     :description "test"
                                     :options (list opt))))
      (setf (clingon:command-args-to-parse cmd) (list "--name="))
      (clingon:initialize-command cmd)
      (clingon:parse-option :long cmd)
      (ok (string= "" (clingon:option-value (clingon:find-option :long cmd "name")))
          "empty string value accepted without error"))))

(deftest print-options-usage-all-hidden
  (testing "print-options-usage with all hidden options"
    (let* ((opt (clingon:make-option :string
                                     :long-name "secret"
                                     :description "secret"
                                     :key :secret
                                     :hidden t))
           (cmd (clingon:make-command :name "test"
                                     :description "test"
                                     :options (list opt))))
      (ok (with-output-to-string (s)
            (clingon:print-options-usage cmd s))
          "does not crash with all hidden options"))))

(deftest initialize-command-idempotent
  (testing "repeated initialize-command does not accumulate options"
    (let* ((parent-opt (clingon:make-option :string
                                            :long-name "global"
                                            :description "global"
                                            :key :global
                                            :persistent t))
           (child (clingon:make-command :name "child"
                                       :description "child"))
           (parent (clingon:make-command :name "parent"
                                        :description "parent"
                                        :options (list parent-opt)
                                        :sub-commands (list child))))
      (declare (ignore parent))
      (clingon:initialize-command child)
      (let ((count-1 (length (clingon:command-options child))))
        (clingon:initialize-command child)
        (ok (= count-1 (length (clingon:command-options child)))
            "option count is the same after repeated initialization")))))

(deftest named-positional-arguments
  (testing "basic positional argument assignment"
    (let* ((cmd (clingon:make-command
                 :name "copy"
                 :description "copy files"
                 :handler (lambda (c) (declare (ignore c)))
                 :arguments (list
                             (clingon:make-argument :name "source" :description "source file" :key :source :required t)
                             (clingon:make-argument :name "dest" :description "destination" :key :dest :required t)))))
      (let ((c (clingon:parse-command-line cmd '("foo.txt" "bar.txt"))))
        (ok (string= "foo.txt" (clingon:getopt c :source)) "source matches")
        (ok (string= "bar.txt" (clingon:getopt c :dest)) "dest matches")
        (ok (null (clingon:command-arguments c)) "no extra free arguments"))))

  (testing "extra args beyond positionals go to command-arguments"
    (let* ((cmd (clingon:make-command
                 :name "copy"
                 :description "copy files"
                 :handler (lambda (c) (declare (ignore c)))
                 :arguments (list
                             (clingon:make-argument :name "source" :description "source file" :key :source :required t)))))
      (let ((c (clingon:parse-command-line cmd '("foo.txt" "extra1" "extra2"))))
        (ok (string= "foo.txt" (clingon:getopt c :source)) "source matches")
        (ok (equal '("extra1" "extra2") (clingon:command-arguments c)) "extra args collected"))))

  (testing "optional positional with default value"
    (let* ((cmd (clingon:make-command
                 :name "greet"
                 :description "greet someone"
                 :handler (lambda (c) (declare (ignore c)))
                 :arguments (list
                             (clingon:make-argument :name "name" :description "person name" :key :name :initial-value "world")))))
      (let ((c (clingon:parse-command-line cmd '())))
        (ok (string= "world" (clingon:getopt c :name)) "default value used"))
      (let ((c (clingon:parse-command-line cmd '("Alice"))))
        (ok (string= "Alice" (clingon:getopt c :name)) "provided value used"))))

  (testing "required positional missing signals error"
    (let* ((cmd (clingon:make-command
                 :name "copy"
                 :description "copy files"
                 :handler (lambda (c) (declare (ignore c)))
                 :arguments (list
                             (clingon:make-argument :name "source" :description "source file" :key :source :required t)
                             (clingon:make-argument :name "dest" :description "destination" :key :dest :required t)))))
      (ok (signals (clingon:parse-command-line cmd '("foo.txt")) 'clingon:missing-required-argument)
          "signals when required positional is missing")))

  (testing "positionals with options"
    (let* ((cmd (clingon:make-command
                 :name "app"
                 :description "app"
                 :handler (lambda (c) (declare (ignore c)))
                 :options (list
                           (clingon:make-option :flag :long-name "verbose" :key :verbose :description "verbose"))
                 :arguments (list
                             (clingon:make-argument :name "file" :description "input file" :key :file :required t)))))
      (let ((c (clingon:parse-command-line cmd '("--verbose" "input.txt"))))
        (ok (clingon:getopt c :verbose) "option is set")
        (ok (string= "input.txt" (clingon:getopt c :file)) "positional assigned after option"))))

  (testing "sub-commands take priority over positionals"
    (let* ((sub (clingon:make-command :name "status" :description "show status"
                                     :handler (lambda (c) (declare (ignore c)))))
           (cmd (clingon:make-command
                 :name "app"
                 :description "app"
                 :handler (lambda (c) (declare (ignore c)))
                 :sub-commands (list sub)
                 :arguments (list
                             (clingon:make-argument :name "target" :description "target" :key :target)))))
      (let ((c (clingon:parse-command-line cmd '("status"))))
        (ok (string= "status" (clingon:command-name c)) "sub-command matched, not positional"))))

  (testing "usage string includes positional names"
    (let* ((cmd (clingon:make-command
                 :name "copy"
                 :description "copy files"
                 :handler (lambda (c) (declare (ignore c)))
                 :arguments (list
                             (clingon:make-argument :name "source" :description "source file" :key :source :required t)
                             (clingon:make-argument :name "dest" :description "destination" :key :dest)))))
      (let ((usage (clingon:command-usage-string cmd)))
        (ok (search "<source>" usage) "required positional shown with angle brackets")
        (ok (search "[<dest>]" usage) "optional positional shown with square brackets"))))

  (testing "help output includes ARGUMENTS section"
    (let* ((cmd (clingon:make-command
                 :name "copy"
                 :description "copy files"
                 :handler (lambda (c) (declare (ignore c)))
                 :arguments (list
                             (clingon:make-argument :name "source" :description "source file" :key :source :required t)))))
      (let ((output (with-output-to-string (s)
                      (clingon:print-usage cmd s))))
        (ok (search "ARGUMENTS:" output) "ARGUMENTS section present")
        (ok (search "source" output) "argument name shown")
        (ok (search "source file" output) "argument description shown"))))

  (testing "argument key collision with option key signals error"
    (ok (signals
         (clingon:make-command
          :name "app"
          :description "app"
          :handler (lambda (c) (declare (ignore c)))
          :options (list (clingon:make-option :string :long-name "file" :description "file" :key :file))
          :arguments (list (clingon:make-argument :name "file" :description "input file" :key :file)))
         'error)
        "signals on argument/option key collision")))
