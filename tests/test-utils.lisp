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

(defun get-neighbors (graph)
  "Returns a function which discovers the adjacent nodes in the given graph.
   The function is meant to be used with the sample graphs from the
   this test package."
  (lambda (name)
    (let ((node (find name graph :key (lambda (x) (getf x :node)))))
      (getf node :neighbors))))

(deftest graph-walk
  (testing "Simple graph"
    (let* ((g '((:node :A :neighbors (:B :C))
                (:node :B :neighbors (:D :A))
                (:node :C :neighbors (:D :A))
                (:node :D :neighbors (:B :C))))
           (dfs-from-a (clingon.utils:walk :A (get-neighbors g) :order :dfs))
           (want-dfs-from-a '(:A :B :D :C))
           (dfs-from-c (clingon.utils:walk :C (get-neighbors g) :order :dfs))
           (want-dfs-from-c '(:C :D :B :A))
           (dfs-from-d (clingon.utils:walk :D (get-neighbors g) :order :dfs))
           (want-dfs-from-d '(:D :B :A :C))
           (bfs-from-a (clingon.utils:walk :A (get-neighbors g) :order :bfs))
           (want-bfs-from-a '(:A :B :C :D)))
      (ok (equal want-dfs-from-a dfs-from-a) "DFS walk from :A root")
      (ok (equal want-dfs-from-c dfs-from-c) "DFS walk from :C root")
      (ok (equal want-dfs-from-d dfs-from-d) "DFS walk from :D root")
      (ok (equal want-bfs-from-a bfs-from-a) "BFS walk from :A root")))

  (testing "Tremaux tree"
    (let* ((g '((:node :A :neighbors (:B :C :E))
                (:node :B :neighbors (:D :F :A))
                (:node :C :neighbors (:G :A))
                (:node :D :neighbors (:B))
                (:node :E :neighbors (:F :A))
                (:node :F :neighbors (:B :E))
                (:node :G :neighbors (:C))))
           (dfs-from-a (clingon.utils:walk :A (get-neighbors g) :order :dfs))
           (want-dfs-from-a '(:A :B :D :F :E :C :G))
           (bfs-from-a (clingon.utils:walk :A (get-neighbors g) :order :bfs))
           (want-bfs-from-a '(:A :B :C :E :D :F :G)))
      (ok (equal want-dfs-from-a dfs-from-a) "DFS walk from :A root")
      (ok (equal want-bfs-from-a bfs-from-a) "BFS walk from :A root"))))

(deftest join-list
  (testing "non-empty list"
    (ok (string= "foo,bar,baz" (clingon:join-list '("foo" "bar" "baz") ","))
        "joined string matches")
    (ok (string= "127.0.0.1" (clingon:join-list '(127 0 0 1) "."))
        "joined string matches"))
  (testing "empty list"
    (ok (string= "" (clingon:join-list nil "."))
        "joined string matches"))
  (testing "list with nil elements"
    (ok (string= "a,NIL,b" (clingon:join-list '("a" nil "b") ","))
        "nil elements do not terminate iteration")))

(deftest levenshtein-distance
  (testing "identical and empty strings"
    (ok (= 0 (clingon:levenshtein-distance "foo" "foo"))
        "identical strings have distance 0")
    (ok (= 0 (clingon:levenshtein-distance "" ""))
        "two empty strings have distance 0")
    (ok (= 3 (clingon:levenshtein-distance "" "abc"))
        "empty to 3 chars is 3 insertions (cost 1 each)")
    (ok (= 9 (clingon:levenshtein-distance "abc" ""))
        "3 chars to empty is 3 deletions (cost 3 each)"))
  (testing "default git weights (insertion 1, deletion 3, substitution 2)"
    (ok (= 1 (clingon:levenshtein-distance "cpy" "copy"))
        "single insertion costs 1")
    (ok (= 3 (clingon:levenshtein-distance "cpy" "cp"))
        "single deletion costs 3")
    (ok (= 2 (clingon:levenshtein-distance "cat" "cut"))
        "single substitution costs 2")
    (ok (< (clingon:levenshtein-distance "ma" "math")
           (clingon:levenshtein-distance "ma" "cp"))
        "a prefix extension ranks closer than an unrelated short name"))
  (testing "custom weights"
    (ok (= 3 (clingon:levenshtein-distance "ab" "abc" :insertion 3))
        "insertion weight is honored")
    (ok (= 2 (clingon:levenshtein-distance "abc" "ab" :deletion 2))
        "deletion weight is honored")))

(deftest hashtable-keys
  (testing "populated table"
    (let ((table (make-hash-table :test #'equal)))
      (setf (gethash "a" table) 1)
      (setf (gethash "b" table) 2)
      (setf (gethash "c" table) 3)
      (ok (equal '("a" "b" "c")
                 (sort (clingon:hashtable-keys table) #'string<))
          "returns all keys present in the table")
      (ok (= (hash-table-count table)
             (length (clingon:hashtable-keys table)))
          "result length matches hash-table-count")))
  (testing "empty table"
    (ok (null (clingon:hashtable-keys (make-hash-table :test #'equal)))
        "empty table yields an empty list")))

(deftest hashtable-values
  (testing "populated table"
    (let ((table (make-hash-table :test #'equal)))
      (setf (gethash "a" table) "x")
      (setf (gethash "b" table) "y")
      (setf (gethash "c" table) "z")
      (ok (equal '("x" "y" "z")
                 (sort (clingon:hashtable-values table) #'string<))
          "returns all values present in the table")
      (ok (= (hash-table-count table)
             (length (clingon:hashtable-values table)))
          "result length matches hash-table-count")))
  (testing "empty table"
    (ok (null (clingon:hashtable-values (make-hash-table :test #'equal)))
        "empty table yields an empty list")))
