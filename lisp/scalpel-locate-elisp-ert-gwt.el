;;; scalpel-locate-elisp-ert-gwt.el --- Locator adapter for ert-gwt tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 OverbearingPearl
;; Author: OverbearingPearl <OverbearingPearl@outlook.com>
;; Assisted-by: GPT:gpt-6-luna, GLM:glm-5.3-flash
;; URL: https://github.com/OverbearingPearl/scalpel
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:

;; `ert-gwt-deftest' generates test names (ert-gwt-deftest-N) at macro
;; expansion time, so they never appear in the source text and the
;; literal name search cannot see them.  This file, on the Scalpel
;; side, registers that definer with the anonymous-definer registry,
;; so ert-gwt itself stays free of Scalpel-specific code: the adapter
;; reads only the file-local property that `ert-gwt-deftest' expansion
;; already records on each generated symbol.

;; ert-gwt is not on MELPA yet, so a hard `require' here breaks CI
;; environments (melpazoid) that lack it.  Load it opportunistically
;; instead: when it is absent the definer still registers, but name
;; extraction quietly yields nil until ert-gwt is available.

;;; Code:

(require 'scalpel-locate-elisp)

(condition-case nil
    (require 'ert-gwt)
  (file-missing nil))

(defun scalpel-locate-elisp-ert-gwt--names (file)
  "Return, in source order, the ert-gwt test names defined in FILE.
Read FILE into a temp buffer and walk its top-level forms with
`read'; for each (`ert-gwt-deftest' ...) call pass the clause list
\(cdr form) to `ert-gwt-name-from-clauses' with the prefix
\(file-name-base FILE), the file's project-relative name context as the hash
context, and a single hash table (with `equal' key comparison,
since keys are clause list objects that only `equal' can match)
shared by all forms of the file, so the naming rule—including the
suffix numbering for duplicated blocks, which is incremented
across the whole file—is applied by the single documented source
of truth that ert-gwt exposes for external tools like this
locator.  The prefix follows the same rule as the runtime
expansion—the base name of the defining file—while the context
keeps equal clauses in same-named files distinct, so generated
names are deterministic for any given FILE.  The context comes
from `ert-gwt-name-context' when that function exists, so the
locator and the runtime agree on a path that is relative to the
project root.  An older ert-gwt without either the optional
context argument or the context function is still accepted.  No
evaluation, no loading, and no session state is touched.  Return
nil when FILE is nil, the file contains no `ert-gwt-deftest'
call, or ert-gwt is not loaded in this Emacs."
  (when (and file
             (file-readable-p file)
             (fboundp 'ert-gwt-name-from-clauses))
    (let ((names nil)
          (seen (make-hash-table :test 'equal)))
      (with-temp-buffer
        (insert-file-contents file)
        (condition-case nil
            (let (form)
              (while t
                (setq form (read (current-buffer)))
                (when (and (consp form)
                           (eq (car form) 'ert-gwt-deftest))
                  (let ((args (list (file-name-base file)
                                    (cdr form)
                                    seen)))
                    (push (apply #'ert-gwt-name-from-clauses
                                 (if (>= (cdr (func-arity
                                               #'ert-gwt-name-from-clauses))
                                         4)
                                     (append args
                                               (list
                                                (if (fboundp 'ert-gwt-name-context)
                                                    (ert-gwt-name-context file)
                                                  (file-truename file))))
                                   args))
                          names)))))
          (end-of-file nil)))
      (nreverse names))))

(scalpel-locate-elisp-register-anonymous-definer
   'ert-gwt-deftest #'scalpel-locate-elisp-ert-gwt--names)

(provide 'scalpel-locate-elisp-ert-gwt)

;;; scalpel-locate-elisp-ert-gwt.el ends here
