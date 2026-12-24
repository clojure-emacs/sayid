;;; sayid-test.el --- Tests for the Sayid Emacs client  -*- lexical-binding: t; -*-

;; Copyright © 2026 Bozhidar Batsov and Sayid contributors

;; This file is NOT part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify it under
;; the terms of the GNU General Public License as published by the Free Software
;; Foundation, either version 3 of the License, or (at your option) any later
;; version.

;;; Commentary:

;; Buttercup tests for the pure, REPL-independent parts of sayid.el.  Anything
;; that talks to nREPL lives behind `sayid--send-sync-request' and is covered by
;; the Clojure-side middleware tests instead.

;;; Code:

(require 'buttercup)
(require 'sayid)

(describe "sayid-mk-font-face"
  (it "maps a type pair to the matching face"
    (expect (sayid-mk-font-face '("type" ("int"))) :to-be 'sayid-int-face)
    (expect (sayid-mk-font-face '("type" ("keyword"))) :to-be 'sayid-keyword-face))
  (it "maps a depth pair to the matching face, cycling every ten levels"
    (expect (sayid-mk-font-face '("fg*" 0)) :to-be 'sayid-depth-1-face)
    (expect (sayid-mk-font-face '("fg*" 3)) :to-be 'sayid-depth-4-face)
    (expect (sayid-mk-font-face '("fg*" 13)) :to-be 'sayid-depth-4-face))
  (it "returns nil for an unknown property pair"
    (expect (sayid-mk-font-face '("nope" 1)) :to-be nil)))

(describe "the buffer-state ring"
  (before-each
    (setq sayid-ring '()))

  (it "pushes new state onto the front"
    (sayid-push-to-ring :a)
    (sayid-push-to-ring :b)
    (expect (sayid-peek-first-in-ring) :to-be :b))

  (it "caps the ring at five entries"
    (dolist (x '(1 2 3 4 5 6 7))
      (sayid-push-to-ring x))
    (expect (length sayid-ring) :to-equal 5)
    (expect (sayid-peek-first-in-ring) :to-be 7))

  (it "swaps the first entry without growing the ring"
    (sayid-push-to-ring :a)
    (sayid-swap-first-in-ring :z)
    (expect (sayid-peek-first-in-ring) :to-be :z)
    (expect (length sayid-ring) :to-equal 1))

  (it "cycles entries forward and back symmetrically"
    (setq sayid-ring '(:a :b :c))
    (expect (sayid-cycle-ring) :to-be :b)
    (expect sayid-ring :to-equal '(:b :c :a))
    (expect (sayid-cycle-ring-back) :to-be :a)
    (expect sayid-ring :to-equal '(:a :b :c))))

(describe "sayid-try-goto-prop"
  (it "moves point to the first span whose property equals VAL, even for numeric values"
    ;; Regression: `id' values arrive as numbers, so comparing them with
    ;; `string=' used to crash with a wrong-type error.
    (with-temp-buffer
      (insert "abcdef")
      (put-text-property 3 5 'id 42)
      (goto-char (point-min))
      (sayid-try-goto-prop 'id 42)
      (expect (point) :to-equal 3)))

  (it "leaves point untouched when no span matches"
    (with-temp-buffer
      (insert "abcdef")
      (goto-char 4)
      (sayid-try-goto-prop 'id 99)
      (expect (point) :to-equal 4))))

(describe "the generated keybinding help"
  ;; The help buffers are rendered straight from the keymaps, so this also
  ;; guards the keymaps against drift.
  (it "lists the live commands bound in the sayid buffer map"
    (let ((help (substitute-command-keys "\\{sayid-mode-map}")))
      (expect help :to-match "sayid-query-id")
      (expect help :to-match "sayid-query-fn")
      (expect help :to-match "sayid-refresh-view")))

  (it "no longer references the collapsed -w-mod commands"
    (expect (substitute-command-keys "\\{sayid-mode-map}")
            :not :to-match "sayid-query-id-w-mod")))

(describe "sayid-tree--node-label"
  (it "renders the call form and its return value"
    (let ((label (sayid-tree--node-label
                  (nrepl-dict "name" "my.ns/foo" "args" '(":a" "1") "return" ":a"))))
      (expect label :to-match "my.ns/foo")
      (expect label :to-match "=>")
      (expect label :to-match ":a")))
  (it "falls back to nil when there is no recorded return"
    (expect (sayid-tree--node-label (nrepl-dict "name" "my.ns/foo"))
            :to-match "nil"))
  (it "shows the thrown cause instead of a return when the call threw"
    (let ((label (sayid-tree--node-label
                  (nrepl-dict "name" "my.ns/boom" "args" '("7")
                              "throw" (nrepl-dict "cause" "boom")))))
      (expect label :to-match "boom")
      (expect label :not :to-match "=>")))
  (it "uses the recorded form for an inner-trace node"
    (let ((label (sayid-tree--node-label
                  (nrepl-dict "name" "apply" "form" "(apply + (map inc xs))"
                              "return" "9"))))
      (expect label :to-match "map inc xs")
      (expect label :to-match "9"))))

(describe "sayid-tree--make-node"
  (it "stashes the whole call dict as the node value"
    (let* ((call (nrepl-dict "name" "my.ns/foo" "return" "1"))
           (node (sayid-tree--make-node call)))
      (expect (cider-tree-view-node-value node) :to-equal call)))
  (it "is expandable only when the call has children"
    (let ((leaf (sayid-tree--make-node (nrepl-dict "name" "f")))
          (parent (sayid-tree--make-node
                   (nrepl-dict "name" "f" "children"
                               (list (nrepl-dict "name" "g"))))))
      (expect (cider-tree-view-node-children-fn leaf) :to-be nil)
      (expect (cider-tree-view-node-children-fn parent) :not :to-be nil)))
  (it "builds child nodes from the call's children"
    (let* ((call (nrepl-dict "name" "f" "children"
                             (list (nrepl-dict "name" "g/child" "return" "2"))))
           (node (sayid-tree--make-node call))
           (children (funcall (cider-tree-view-node-children-fn node))))
      (expect (length children) :to-equal 1)
      (expect (cider-tree-view-node-label (car children)) :to-match "g/child"))))

(describe "sayid-tree--value-targets"
  (it "offers the return and each named argument, with their def-value paths"
    (let ((targets (sayid-tree--value-targets
                    (nrepl-dict "return" "42"
                                "arg-map" (nrepl-dict "x" "1" "y" "2")))))
      (expect (cdr (assoc "return" targets)) :to-equal '("return"))
      (expect (cdr (assoc "arg x" targets)) :to-equal '("arg-map" "x"))
      (expect (cdr (assoc "arg y" targets)) :to-equal '("arg-map" "y"))))
  (it "offers the throw instead of a return when the call threw"
    (let ((targets (sayid-tree--value-targets
                    (nrepl-dict "throw" (nrepl-dict "cause" "boom")
                                "arg-map" (nrepl-dict "x" "1")))))
      (expect (assoc "return" targets) :to-be nil)
      (expect (cdr (assoc "throw" targets)) :to-equal '("throw"))
      (expect (cdr (assoc "arg x" targets)) :to-equal '("arg-map" "x")))))

(describe "the empty states"
  (before-each
    ;; Stand in for `cider-popup-buffer': a fresh buffer in the right mode,
    ;; without needing window management in batch mode.
    (spy-on 'cider-popup-buffer :and-call-fake
            (lambda (name _select mode _ancillary)
              (with-current-buffer (get-buffer-create name)
                (funcall mode)
                (current-buffer)))))
  (after-each
    (dolist (name '("*sayid-tree*" "*sayid-traced*"))
      (when (get-buffer name)
        (kill-buffer name))))

  (it "renders the workspace tree with a getting-started hint instead of erroring"
    (spy-on 'sayid-req-get-value :and-return-value nil)
    (sayid-tree-view-workspace)
    (with-current-buffer "*sayid-tree*"
      (expect (buffer-string) :to-match "workspace is empty")
      (expect (buffer-string) :to-match "sayid-trace-ns-in-file")))

  (it "renders the traced view with a how-to-trace hint instead of erroring"
    (spy-on 'sayid-req-get-value :and-return-value nil)
    (sayid-show-traced)
    (with-current-buffer "*sayid-traced*"
      (expect (buffer-string) :to-match "Nothing is traced yet")
      (expect (buffer-string) :to-match "sayid-trace-ns-in-file")))

  (it "shows no hint when the workspace has recorded calls"
    (spy-on 'sayid-req-get-value :and-return-value
            (list (nrepl-dict "id" "1" "name" "my.ns/foo" "return" "42")))
    (sayid-tree-view-workspace)
    (with-current-buffer "*sayid-tree*"
      (expect (buffer-string) :not :to-match "workspace is empty")
      (expect (buffer-string) :to-match "my.ns/foo"))))

(describe "sayid--trace-fn-at-point"
  (before-each
    (spy-on 'message)
    (spy-on 'sayid--refresh-traced-if-visible))

  (it "describes a fresh outer trace and points at the workspace view"
    (spy-on 'sayid--send-sync-request :and-return-value
            (nrepl-dict "sym" "my.ns/foo" "was-traced" 0))
    (sayid-trace-fn)
    (expect (apply #'format (spy-calls-args-for 'message 0))
            :to-match "Outer-traced my\\.ns/foo")
    (expect 'sayid--refresh-traced-if-visible :to-have-been-called))

  (it "reports switching the trace kind when the fn was already traced"
    (spy-on 'sayid--send-sync-request :and-return-value
            (nrepl-dict "sym" "my.ns/foo" "was-traced" 1))
    (sayid-trace-fn-inner)
    (expect (apply #'format (spy-calls-args-for 'message 0))
            :to-match "Switched my\\.ns/foo to an inner trace"))

  (it "refuses to enable a trace that doesn't exist, naming the remedy"
    (spy-on 'sayid--send-sync-request :and-return-value
            (nrepl-dict "sym" "my.ns/foo" "was-traced" 0))
    (expect (sayid-trace-fn-enable) :to-throw 'user-error)
    (expect 'message :not :to-have-been-called))

  (it "reports a removed trace even when the workspace didn't list it"
    (spy-on 'sayid--send-sync-request :and-return-value
            (nrepl-dict "sym" "my.ns/foo" "was-traced" 0))
    (sayid-trace-fn-remove)
    (expect (apply #'format (spy-calls-args-for 'message 0))
            :to-match "Removed the trace on my\\.ns/foo"))

  (it "errors when point isn't on a function"
    (spy-on 'sayid--send-sync-request :and-return-value
            (nrepl-dict "value" ""))
    (expect (sayid-trace-fn) :to-throw 'user-error))

  (it "still works against a pre-0.8 middleware's string reply"
    (spy-on 'sayid--send-sync-request :and-return-value
            (nrepl-dict "value" "my.ns/foo"))
    (sayid-trace-fn-enable)
    (expect (apply #'format (spy-calls-args-for 'message 0))
            :to-match "Enabled the trace on my\\.ns/foo"))

  (it "surfaces a middleware error instead of blaming the cursor"
    (spy-on 'sayid--send-sync-request :and-return-value
            (nrepl-dict "ex" "clojure.lang.ExceptionInfo"))
    (expect (sayid-trace-fn)
            :to-throw 'user-error '("Sayid failed: clojure.lang.ExceptionInfo")))

  (it "keeps the old command names alive as obsolete aliases"
    (dolist (old '(sayid-outer-trace-fn sayid-inner-trace-fn
                                        sayid-remove-trace-fn))
      (expect (fboundp old) :to-be-truthy)
      (expect (get old 'byte-obsolete-info) :to-be-truthy)))

  (it "binds the DWIM trace command under t t"
    (expect (lookup-key sayid-clj-mode-keys (kbd "t t"))
            :to-be 'sayid-trace-fn)))

(describe "sayid-reset-workspace"
  (it "does nothing when the user declines the confirmation"
    (spy-on 'y-or-n-p :and-return-value nil)
    (spy-on 'sayid--send-sync-request)
    (sayid-reset-workspace)
    (expect 'sayid--send-sync-request :not :to-have-been-called))

  (it "resets after the user confirms"
    (spy-on 'y-or-n-p :and-return-value t)
    (spy-on 'sayid--send-sync-request)
    (sayid-reset-workspace)
    (expect 'sayid--send-sync-request :to-have-been-called-with
            '("op" "sayid-reset-workspace"))))

(describe "the refresh bindings"
  (it "bind g in both tree buffers"
    (expect (lookup-key sayid-tree-mode-map (kbd "g"))
            :to-be 'sayid-tree-refresh)
    (expect (lookup-key sayid-traced-tree-mode-map (kbd "g"))
            :to-be 'sayid-traced-refresh))

  (it "re-runs the fetch that produced the tree buffer"
    (spy-on 'cider-popup-buffer :and-call-fake
            (lambda (name _select mode _ancillary)
              (with-current-buffer (get-buffer-create name)
                (funcall mode)
                (current-buffer))))
    (spy-on 'sayid-req-get-value :and-return-value
            (list (nrepl-dict "id" "1" "name" "my.ns/foo" "return" "1")))
    (sayid-tree--show-fn-query "my.ns/foo" "")
    (with-current-buffer "*sayid-tree*"
      (sayid-tree-refresh))
    (expect (spy-calls-count 'sayid-req-get-value) :to-equal 2)
    (expect (car (spy-calls-args-for 'sayid-req-get-value 1))
            :to-equal '("op" "sayid-query-by-fn-data" "fn-name" "my.ns/foo" "mod" ""))
    (kill-buffer "*sayid-tree*"))

  (it "renders an emptied query as an empty view instead of erroring"
    (spy-on 'cider-popup-buffer :and-call-fake
            (lambda (name _select mode _ancillary)
              (with-current-buffer (get-buffer-create name)
                (funcall mode)
                (current-buffer))))
    (let ((first-call t))
      (spy-on 'sayid-req-get-value :and-call-fake
              (lambda (_req)
                (prog1 (when first-call
                         (list (nrepl-dict "id" "1" "name" "my.ns/foo"
                                           "return" "1")))
                  (setq first-call nil)))))
    (sayid-tree--show-fn-query "my.ns/foo" "")
    (with-current-buffer "*sayid-tree*"
      (sayid-tree-refresh)
      (expect (buffer-string) :to-match "no longer matches"))
    (kill-buffer "*sayid-tree*"))

  (it "keeps the namespace filter when refreshing the visible traced view"
    (let ((buf (get-buffer-create "*traced-test*")))
      (with-current-buffer buf
        (setq-local sayid-traced--ns "my.ns"))
      (spy-on 'get-buffer-window :and-return-value (selected-window))
      (spy-on 'window-buffer :and-return-value buf)
      (spy-on 'sayid-show-traced)
      (sayid--refresh-traced-if-visible)
      (expect 'sayid-show-traced :to-have-been-called-with "my.ns")
      (kill-buffer buf))))

(describe "sayid-tree-inspect"
  (before-each
    (spy-on 'sayid-send-and-message)
    (spy-on 'cider-inspect-expr)
    (spy-on 'cider-current-ns :and-return-value "user"))

  (it "defs the return value server-side and opens it in the inspector"
    (spy-on 'sayid-tree--call-at-point :and-return-value
            (nrepl-dict "id" "7" "return" "42"))
    (sayid-tree-inspect)
    (expect 'sayid-send-and-message :to-have-been-called-with
            '("op" "sayid-def-value" "trace-id" "7" "path" ("return")))
    (expect 'cider-inspect-expr :to-have-been-called-with "$s/*" "user"))

  (it "falls back to the throw when the call has no return"
    (spy-on 'sayid-tree--call-at-point :and-return-value
            (nrepl-dict "id" "7" "throw" (nrepl-dict "cause" "boom")))
    (sayid-tree-inspect)
    (expect 'sayid-send-and-message :to-have-been-called-with
            '("op" "sayid-def-value" "trace-id" "7" "path" ("throw")))
    (expect 'cider-inspect-expr :to-have-been-called-with "$s/*" "user"))

  (it "errors without touching the server when there is nothing to inspect"
    (spy-on 'sayid-tree--call-at-point :and-return-value (nrepl-dict "id" "7"))
    (expect (sayid-tree-inspect) :to-throw 'user-error)
    (expect 'sayid-send-and-message :not :to-have-been-called)
    (expect 'cider-inspect-expr :not :to-have-been-called))

  (it "errors when the prefix-arg prompt selects nothing"
    (spy-on 'sayid-tree--call-at-point :and-return-value
            (nrepl-dict "id" "7" "return" "42"))
    (spy-on 'completing-read :and-return-value "")
    (expect (sayid-tree-inspect '(4)) :to-throw 'user-error)
    (expect 'sayid-send-and-message :not :to-have-been-called)
    (expect 'cider-inspect-expr :not :to-have-been-called)))

(describe "the tree value commands"
  (before-each
    (spy-on 'sayid-tree--call-at-point :and-return-value
            (nrepl-dict "id" "7" "return" "42")))

  (it "def a captured value to $s/*"
    (spy-on 'sayid-send-and-message)
    (sayid-tree-def-value)
    (expect 'sayid-send-and-message :to-have-been-called-with
            '("op" "sayid-def-value" "trace-id" "7" "path" ("return"))))

  (it "pretty-print a captured value"
    (spy-on 'sayid-req-insert-content)
    (spy-on 'sayid-select-pprint-buf)
    (spy-on 'sayid-select-default-buf)
    (sayid-tree-pprint)
    (expect 'sayid-req-insert-content :to-have-been-called-with
            '("op" "sayid-pprint-value" "trace-id" "7" "path" ("return"))))

  (it "put a reproduction expression in the kill ring"
    (spy-on 'sayid-req-get-value :and-return-value "(my.ns/foo 42)")
    (spy-on 'message)
    (sayid-tree-gen-instance-expr)
    (expect (current-kill 0) :to-equal "(my.ns/foo 42)"))

  (it "report when no reproduction expression could be generated"
    (spy-on 'sayid-req-get-value :and-return-value "")
    (spy-on 'kill-new)
    (spy-on 'message)
    (sayid-tree-gen-instance-expr)
    (expect 'kill-new :not :to-have-been-called)))

(describe "sayid-query-form-at-point"
  (it "renders the matching calls in the tree view"
    (spy-on 'cider-popup-buffer :and-call-fake
            (lambda (name _select mode _ancillary)
              (with-current-buffer (get-buffer-create name)
                (funcall mode)
                (current-buffer))))
    (spy-on 'sayid-req-get-value :and-return-value
            (list (nrepl-dict "id" "1" "name" "my.ns/foo" "return" "1")))
    (sayid-tree--show-form-query "/tmp/a.clj" 3)
    (with-current-buffer "*sayid-tree*"
      (expect (buffer-string) :to-match "my.ns/foo"))
    (kill-buffer "*sayid-tree*"))

  (it "errors when nothing was recorded for the form"
    (spy-on 'sayid-req-get-value :and-return-value nil)
    (expect (sayid-tree--show-form-query "/tmp/a.clj" 3)
            :to-throw 'user-error))

  (it "falls back to the legacy view when the middleware lacks the data op"
    (spy-on 'cider-nrepl-op-supported-p :and-return-value nil)
    (spy-on 'buffer-file-name :and-return-value "/tmp/a.clj")
    (spy-on 'sayid-req-insert-content)
    (sayid-query-form-at-point)
    (expect (car (spy-calls-args-for 'sayid-req-insert-content 0))
            :to-equal (list "op" "sayid-query-form-at-point"
                            "file" "/tmp/a.clj"
                            "line" (line-number-at-pos)))))

(describe "sayid-buf-inspect-at-point"
  (before-each
    (spy-on 'sayid-send-and-message)
    (spy-on 'cider-inspect-expr)
    (spy-on 'cider-current-ns :and-return-value "user"))

  (it "defs the value at point server-side and opens it in the inspector"
    (with-temp-buffer
      (insert (propertize "42" 'id "7" 'path '("return")))
      (goto-char (point-min))
      (sayid-buf-inspect-at-point))
    (expect 'sayid-send-and-message :to-have-been-called-with
            '("op" "sayid-def-value" "trace-id" "7" "path" ("return")))
    (expect 'cider-inspect-expr :to-have-been-called-with "$s/*" "user"))

  (it "errors without touching the server when point has no value"
    (with-temp-buffer
      (insert "no properties here")
      (goto-char (point-min))
      (expect (sayid-buf-inspect-at-point) :to-throw 'user-error))
    (expect 'sayid-send-and-message :not :to-have-been-called)
    (expect 'cider-inspect-expr :not :to-have-been-called)))

(describe "sayid--jump-to-file"
  (before-each
    (spy-on 'cider-nrepl-op-supported-p :and-return-value t)
    (spy-on 'cider-find-file :and-return-value 'the-buffer)
    (spy-on 'cider-jump-to))

  (it "opens the URL the middleware resolves the recorded file to"
    (spy-on 'sayid-req-get-value
            :and-return-value "jar:file:/m2/lib.jar!/my/ns.clj")
    (sayid--jump-to-file "my/ns.clj" 3)
    (expect 'sayid-req-get-value :to-have-been-called-with
            '("op" "sayid-resolve-file" "file" "my/ns.clj"))
    (expect 'cider-find-file :to-have-been-called-with
            "jar:file:/m2/lib.jar!/my/ns.clj")
    (expect 'cider-jump-to :to-have-been-called-with 'the-buffer '(3)))

  (it "opens a file Emacs can see without asking the server"
    ;; e.g. a trace cached in a buffer after the REPL is gone
    (let ((file (make-temp-file "sayid-src" nil ".clj")))
      (unwind-protect
          (progn
            (spy-on 'sayid-req-get-value)
            (spy-on 'find-file-noselect :and-return-value 'the-local-buffer)
            (sayid--jump-to-file file 3)
            (expect 'cider-nrepl-op-supported-p :not :to-have-been-called)
            (expect 'sayid-req-get-value :not :to-have-been-called)
            ;; `cider-find-file' would apply `cider-path-translations' to it
            (expect 'cider-find-file :not :to-have-been-called)
            (expect 'find-file-noselect :to-have-been-called-with file)
            (expect 'cider-jump-to :to-have-been-called-with
                    'the-local-buffer '(3)))
        (delete-file file))))

  (it "finds a relative file under the buffer's directory without asking the server"
    (let* ((default-directory (file-name-as-directory
                               (make-temp-file "sayid-proj" t)))
           (file (expand-file-name "my/ns.clj")))
      (unwind-protect
          (progn
            (make-directory (file-name-directory file) t)
            (write-region "" nil file)
            (spy-on 'sayid-req-get-value)
            (spy-on 'find-file-noselect :and-return-value 'the-local-buffer)
            (sayid--jump-to-file "my/ns.clj" nil)
            (expect 'sayid-req-get-value :not :to-have-been-called)
            (expect 'find-file-noselect :to-have-been-called-with "my/ns.clj")
            (expect 'cider-jump-to :to-have-been-called-with
                    'the-local-buffer nil))
        (delete-directory default-directory t))))

  (it "hands an absolute file Emacs can't see to cider-find-file as it is"
    ;; it may still map it through TRAMP or the path translations
    (spy-on 'sayid-req-get-value)
    (sayid--jump-to-file "/no/such/proj/src/my/ns.clj" nil)
    (expect 'sayid-req-get-value :not :to-have-been-called)
    (expect 'cider-find-file :to-have-been-called-with
            "/no/such/proj/src/my/ns.clj")
    (expect 'cider-jump-to :to-have-been-called-with 'the-buffer nil))

  (it "looks a relative file up under the source roots when the middleware predates the op"
    (let* ((root (make-temp-file "sayid-root" t))
           (file (file-name-concat root "my/ns.clj")))
      (unwind-protect
          (progn
            (make-directory (file-name-directory file) t)
            (write-region "" nil file)
            (spy-on 'cider-nrepl-op-supported-p :and-return-value nil)
            (spy-on 'sayid-req-get-value :and-return-value (list "/nowhere" root))
            (spy-on 'find-file-noselect :and-return-value 'the-local-buffer)
            (sayid--jump-to-file "my/ns.clj" 3)
            (expect 'sayid-req-get-value :to-have-been-called-with
                    '("op" "sayid-find-all-ns-roots"))
            (expect 'find-file-noselect :to-have-been-called-with file)
            (expect 'cider-find-file :not :to-have-been-called))
        (delete-directory root t))))

  (it "errors when the middleware can't resolve the file"
    (spy-on 'sayid-req-get-value :and-return-value "")
    (expect (sayid--jump-to-file "NO_SOURCE_PATH" 1) :to-throw 'user-error)
    (expect 'cider-find-file :not :to-have-been-called)
    (expect 'cider-jump-to :not :to-have-been-called))

  (it "errors without asking the server when no file was recorded"
    (expect (sayid--jump-to-file nil nil) :to-throw 'user-error)
    (expect 'cider-nrepl-op-supported-p :not :to-have-been-called)))

(describe "sayid-gen-instance-expr"
  (before-each
    (spy-on 'sayid-req-get-value :and-return-value "(my.ns/f $s/a)")
    (spy-on 'kill-new)
    (spy-on 'message))

  (it "copies the expression and jumps to the source"
    (spy-on 'sayid-buffer-nav-from-point)
    (with-temp-buffer (sayid-gen-instance-expr))
    (expect 'kill-new :to-have-been-called-with "(my.ns/f $s/a)")
    (expect 'sayid-buffer-nav-from-point :to-have-been-called)
    (expect 'message :to-have-been-called-with
            "Written to kill ring: %s" "(my.ns/f $s/a)"))

  (it "still copies the expression when the source can't be found"
    (spy-on 'sayid-buffer-nav-from-point
            :and-call-fake (lambda () (user-error "Source file not found: x")))
    (with-temp-buffer (sayid-gen-instance-expr))
    (expect 'kill-new :to-have-been-called-with "(my.ns/f $s/a)")
    (expect 'message :to-have-been-called-with
            "Written to kill ring: %s (source file not found)" "(my.ns/f $s/a)")))

(describe "sayid-tree--query-title"
  (it "names the query kind and selector"
    (expect (sayid-tree--query-title "fn" "my.ns/foo" "")
            :to-equal "Query: fn my.ns/foo"))
  (it "appends the modifier when one is given"
    (expect (sayid-tree--query-title "id" "42" "d3")
            :to-equal "Query: id 42 [d3]")))

(describe "sayid-traced--ns-node"
  (it "labels the group with its namespace and lists its functions as children"
    (let* ((group (nrepl-dict "ns" "my.ns"
                              "fns" (list (nrepl-dict "name" "foo"
                                                      "file" "my/ns.clj" "line" 3))))
           (node (sayid-traced--ns-node group))
           (children (funcall (cider-tree-view-node-children-fn node))))
      (expect (cider-tree-view-node-label node) :to-match "my.ns")
      ;; the group rides along so namespace-level actions can use it
      (expect (cider-tree-view-node-value node) :to-equal group)
      (expect (length children) :to-equal 1)
      (expect (cider-tree-view-node-label (car children)) :to-match "foo")
      (expect (cider-tree-view-node-value (car children)) :to-equal
              (nrepl-dict "name" "foo" "file" "my/ns.clj" "line" 3)))))

(describe "sayid-menu"
  (it "is a transient prefix"
    (expect (fboundp 'sayid-menu) :to-be-truthy)
    (expect (get 'sayid-menu 'transient--layout) :not :to-be nil))

  (it "uses the same key sequences as the classic prefix map"
    ;; The menu should teach the keys, not invent new ones: every command it
    ;; lists must sit on the identical key sequence in `sayid-clj-mode-keys'.
    (dolist (cmd '(sayid-trace-fn sayid-trace-fn-inner sayid-trace-fn-outer
                                  sayid-trace-ns-in-file sayid-trace-ns-by-pattern
                                  sayid-trace-all-ns-in-dir sayid-show-traced
                                  sayid-show-traced-ns sayid-trace-fn-enable
                                  sayid-trace-fn-disable sayid-trace-fn-remove
                                  sayid-trace-enable-all sayid-trace-disable-all
                                  sayid-kill-all-traces sayid-tree-view-workspace
                                  sayid-query-form-at-point sayid-load-enable-clear
                                  sayid-clear-log sayid-reset-workspace
                                  sayid-tap-trace sayid-capture-baseline
                                  sayid-diff-traces sayid-set-view sayid-show-help))
      (expect (sayid--menu-key cmd) :to-equal
              (key-description
               (where-is-internal cmd (list sayid-clj-mode-keys) t)))))

  (it "reports the missing REPL in the header"
    (spy-on 'cider-connected-p :and-return-value nil)
    (expect (sayid--menu-description) :to-match "no REPL"))

  (it "reports a missing middleware in the header"
    (spy-on 'cider-connected-p :and-return-value t)
    (spy-on 'cider-nrepl-op-supported-p :and-return-value nil)
    (expect (sayid--menu-description) :to-match "middleware not loaded"))

  (it "shows live traced/recorded state when connected"
    (spy-on 'cider-connected-p :and-return-value t)
    (spy-on 'cider-nrepl-op-supported-p :and-return-value t)
    (spy-on 'sayid-req-get-value :and-call-fake
            (lambda (req)
              (pcase (cadr req)
                ("sayid-get-trace-count" 3)
                ("sayid-get-enabled-trace-count" 2)
                ("sayid-get-log-count" 12))))
    (expect (sayid--menu-description)
            :to-match "3 traced (2 enabled) | 12 calls recorded")))

(describe "sayid-setup-package"
  (it "binds the prefix to the menu by default"
    (let ((clojure-mode-map (make-sparse-keymap))
          (sayid-use-menu t))
      (sayid-setup-package)
      (expect (lookup-key clojure-mode-map (kbd "C-c s")) :to-be 'sayid-menu)))

  (it "binds the classic prefix map when the menu is disabled"
    (let ((clojure-mode-map (make-sparse-keymap))
          (sayid-use-menu nil))
      (sayid-setup-package)
      (expect (lookup-key clojure-mode-map (kbd "C-c s w"))
              :to-be 'sayid-tree-view-workspace))))

(provide 'sayid-test)
;;; sayid-test.el ends here
