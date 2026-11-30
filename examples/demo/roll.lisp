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

(in-package :clingon.demo)

(defun roll/options ()
  "Returns the options for the `roll' command"
  (list
   (clingon:make-option :list/enum
			:description "dice to roll"
			:short-name #\d
			:long-name "die"
			:required t
			:items '(("d4" . 4)
				 ("d6" . 6)
				 ("d8" . 8)
				 ("d10" . 10)
				 ("d12" . 12)
				 ("d20" . 20))
			:key :roll/dice)))

(defun roll/handler (cmd)
  "Handler for the `roll' command"
  ;; A freshly started image resets *random-state* to the same default
  ;; seed, so seed it from entropy to get different rolls on each run.
  (setf *random-state* (make-random-state t))
  (let ((dice (clingon:getopt cmd :roll/dice)))
    (dolist (sides dice)
      (format t "d~A -> ~A~%" sides (1+ (random sides))))))

(defun roll/command ()
  "Creates a new command to roll one or more dice"
  (clingon:make-command
   :name "roll"
   :usage "-d <DIE> ..."
   :description "roll one or more dice"
   :options (roll/options)
   :handler #'roll/handler
   :examples '(("Roll a single d20:" . "clingon-demo roll -d d20")
	       ("Roll a few dice:" . "clingon-demo roll -d d6 -d d6 -d d20"))))
