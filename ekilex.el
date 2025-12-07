;;; ekilex.el --- Ekilex/Sõnaveeb lookup for Emacs -*- lexical-binding: t; -*-

;; Compact dictionary-style integration for Ekilex.
;; - Fetches data via Ekilex API with an API key
;; - Shows definition, POS, examples, and inflection paradigm
;; - UTF-8 safe
;;
;; You need an Ekilex account and an API key with read permissions.
;; Do NOT include any "READ" suffix shown in the UI.

(require 'url)
(require 'json)
(require 'subr-x)

;;; ---------------------------------------------------------------------------
;;; Customization
;;; ---------------------------------------------------------------------------

(defgroup ekilex nil
  "Ekilex (Estonian lexicon) lookup."
  :group 'external)

(defcustom ekilex-api-key nil
  "Your Ekilex API key.
Get this from your Ekilex user profile page. Do NOT include any trailing READ."
  :type 'string
  :group 'ekilex)

(defcustom ekilex-base-url "https://ekilex.ee"
  "Base URL for Ekilex API."
  :type 'string
  :group 'ekilex)

(defcustom ekilex-definition-language 'est
  "Preferred language for definitions in Ekilex dictionary output.
Currently:
  'est – Estonian definitions (what Ekilex mostly has)
  'eng – English, falls back to Estonian if missing."
  :type '(choice (const :tag "Estonian" est)
                 (const :tag "English (fallback to Estonian)" eng))
  :group 'ekilex)

(defcustom ekilex-max-examples 3
  "Maximum number of example sentences to show in the main dictionary view."
  :type 'integer
  :group 'ekilex)

;;; ---------------------------------------------------------------------------
;;; Internal state (buffer-local)
;;; ---------------------------------------------------------------------------

(defvar-local ekilex--current-word nil)
(defvar-local ekilex--current-word-id nil)
(defvar-local ekilex--current-details nil)
(defvar-local ekilex--current-paradigms nil)
(defvar-local ekilex--current-search-data nil)

;;; ---------------------------------------------------------------------------
;;; Helpers: API and JSON
;;; ---------------------------------------------------------------------------

(defun ekilex--ensure-api-key ()
  "Signal error if no API key is set."
  (unless (and ekilex-api-key
               (stringp ekilex-api-key)
               (not (string-empty-p ekilex-api-key)))
    (user-error "Set `ekilex-api-key` first (M-x customize-variable RET ekilex-api-key RET)")))

(defun ekilex--word-search-url (word)
  "Build Ekilex search URL for WORD."
  (format "%s/api/word/search/%s"
          ekilex-base-url
          (url-hexify-string word)))

(defun ekilex--word-details-url (word-id)
  "Build Ekilex details URL for WORD-ID."
  (format "%s/api/word/details/%s" ekilex-base-url word-id))

(defun ekilex--paradigm-details-url (word-id)
  "Build Ekilex paradigm details URL for WORD-ID."
  (format "%s/api/paradigm/details/%s" ekilex-base-url word-id))

(defun ekilex--fetch-json (url)
  "Fetch JSON from URL as UTF-8 and return it as an Emacs Lisp object."
  (ekilex--ensure-api-key)
  (let* ((url-request-method "GET")
         (url-request-extra-headers
          `(("Accept" . "application/json; charset=utf-8")
            ("ekilex-api-key" . ,ekilex-api-key)))
         (buf (url-retrieve-synchronously url t t 10)))
    (unless buf (error "No response from Ekilex"))
    (with-current-buffer buf
      (goto-char (point-min))
      (unless (re-search-forward "\n\n" nil t)
        (error "Invalid Ekilex response (no header/body separator)"))
      (let* ((body-start (point))
             (raw-bytes (buffer-substring-no-properties body-start (point-max)))
             (utf8-text (decode-coding-string raw-bytes 'utf-8)))
        (let ((json-object-type 'alist)
              (json-array-type 'list)
              (json-key-type 'symbol))
          (kill-buffer buf)
          (json-read-from-string utf8-text))))))

(defun ekilex--first-word-from-search (data)
  "Return the first word object from Ekilex search DATA, or nil."
  (let ((words (alist-get 'words data)))
    (cond
     ((vectorp words) (and (> (length words) 0) (aref words 0)))
     ((and (listp words) words) (car words))
     (t nil))))

;;; ---------------------------------------------------------------------------
;;; Extracting meaning, definitions, POS, examples
;;; ---------------------------------------------------------------------------

(defun ekilex--find-meaning (tree)
  "Recursively search TREE for a `(meaning ...)` node.
Return its alist (cdr), or nil."
  (cond
   ((null tree) nil)
   ((and (consp tree)
         (eq (car tree) 'meaning))
    (cdr tree))
   ((consp tree)
    (or (ekilex--find-meaning (car tree))
        (ekilex--find-meaning (cdr tree))))
   (t nil)))

(defun ekilex--extract-definitions (details)
  "Return list of (lang . value) definitions from DETAILS."
  (let* ((meaning (ekilex--find-meaning details))
         (defs (and meaning (alist-get 'definitions meaning))))
    (when defs
      (mapcar (lambda (d)
                (cons (alist-get 'lang d)
                      (alist-get 'value d)))
              defs))))

(defun ekilex--choose-definition (defs)
  "Choose a definition from DEFS based on `ekilex-definition-language`."
  (let ((preferred (symbol-name ekilex-definition-language)))
    (or (cdr (assoc preferred defs))
        (cdr (assoc "eng" defs))
        (cdr (assoc "est" defs))
        (cdr (car defs)))))

(defun ekilex--find-pos-node (tree)
  "Recursively search TREE for a node with (name . \"POS\").
Return that alist or nil."
  (cond
   ((null tree) nil)
   ((and (consp tree)
         (not (symbolp (car tree)))
         (alist-get 'name tree)
         (string= (alist-get 'name tree) "POS"))
    tree)
   ((consp tree)
    (or (ekilex--find-pos-node (car tree))
        (ekilex--find-pos-node (cdr tree))))
   (t nil)))

(defun ekilex--pos-labels-from-node (node)
  "Return (code-string . value-string) from POS NODE."
  (when node
    (cons (alist-get 'code node)
          (alist-get 'value node))))

(defun ekilex--pos-english-from-code (code)
  "Map Ekilex POS CODE (like \"s\") to an English label."
  (pcase code
    ("s" "noun")
    ("v" "verb")
    ("a" "adjective")
    ("adv" "adverb")
    ("prn" "pronoun")
    ("num" "numeral")
    ("prep" "preposition")
    ("post" "postposition")
    ("conj" "conjunction")
    ("intj" "interjection")
    (_ nil)))

(defun ekilex--extract-examples (details)
  "Extract example sentences from DETAILS.
Returns a list of strings (up to `ekilex-max-examples`)."
  (let (results)
    (cl-labels ((walk (node)
                  (cond
                   ((null node) nil)
                   ((and (consp node)
                         (eq (car node) 'usages))
                    (dolist (u (cdr node))
                      (let ((val (alist-get 'value u))
                            (lang (alist-get 'lang u)))
                        (when (and (stringp val)
                                   (string= lang "est"))
                          (push val results)))))
                   ((consp node)
                    (walk (car node))
                    (walk (cdr node))))))
      (walk details))
    (seq-take (nreverse results) ekilex-max-examples)))

;;; ---------------------------------------------------------------------------
;;; Paradigm extraction & formatting
;;; ---------------------------------------------------------------------------

(defun ekilex--first-paradigm (paradigms)
  "Return the first paradigm entry from PARADIGMS."
  (cond
   ((vectorp paradigms) (and (> (length paradigms) 0) (aref paradigms 0)))
   ((and (listp paradigms) paradigms) (car paradigms))
   (t nil)))

(defun ekilex--morph-code-label-et (code)
  "Return Estonian case label for morph CODE, or CODE itself if unknown."
  (pcase code
    ;; Singular
    ("SgN"  "Nominatiiv")
    ("SgG"  "Genitiiv")
    ("SgP"  "Partitiiv")
    ("SgIll" "Illatiiv")
    ("SgIn" "Inessiiv")
    ("SgEl" "Elatiiv")
    ("SgAll" "Allatiiv")
    ("SgAd" "Adessiiv")
    ("SgAbl" "Ablatiiv")
    ("SgTr" "Translatiiv")
    ("SgTer" "Terminatiiv")
    ("SgEs" "Essiiv")
    ("SgAb" "Abessiiv")
    ;; Plural
    ("PlN"  "Nominatiiv (mitmus)")
    ("PlG"  "Genitiiv (mitmus)")
    ("PlP"  "Partitiiv (mitmus)")
    ("PlIll" "Illatiiv (mitmus)")
    ("PlIn" "Inessiiv (mitmus)")
    ("PlEl" "Elatiiv (mitmus)")
    ("PlAll" "Allatiiv (mitmus)")
    ("PlAd" "Adessiiv (mitmus)")
    ("PlAbl" "Ablatiiv (mitmus)")
    ("PlTr" "Translatiiv (mitmus)")
    ("PlTer" "Terminatiiv (mitmus)")
    ("PlEs" "Essiiv (mitmus)")
    ("PlAb" "Abessiiv (mitmus)")
    (_ code)))

(defun ekilex--group-paradigm-forms (paradigm)
  "Group PARADIGM forms by morphGroup1 (ainsus/mitmus).
Return an alist ((group-name . list-of-forms) ...)."
  (let ((forms (alist-get 'paradigmForms paradigm))
        groups)
    (dolist (f forms)
      (let* ((group (alist-get 'morphGroup1 f))
             (gname (or group "Muu"))
             (bucket (assoc gname groups)))
        (if bucket
            (setcdr bucket (cons f (cdr bucket)))
          (push (cons gname (list f)) groups))))
    (nreverse
     (mapcar (lambda (g)
               (cons (car g) (nreverse (cdr g))))
             groups))))

(defun ekilex--insert-paradigm (paradigms)
  "Insert paradigm table for PARADIGMS at point."
  (let ((par (ekilex--first-paradigm paradigms)))
    (if (not par)
        (insert "No paradigm data.\n")
      (let ((groups (ekilex--group-paradigm-forms par)))
        (dolist (grp groups)
          (let ((gname (car grp))
                (forms (cdr grp)))
            (insert (format "%s:\n"
                            (capitalize (or gname "Muu"))))
            (dolist (f forms)
              (let* ((code (alist-get 'morphCode f))
                     (form (alist-get 'value f))
                     (exists (alist-get 'morphExists f)))
                (when (and exists
                           (stringp form)
                           (not (string= form "-")))
                  (insert (format "  %-5s %-26s %s\n"
                                  code
                                  (ekilex--morph-code-label-et code)
                                  form)))))
            (insert "\n")))))))

;;; ---------------------------------------------------------------------------
;;; Major mode and helpers
;;; ---------------------------------------------------------------------------

(defvar ekilex-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "q") #'quit-window)
    (define-key map (kbd "e") #'ekilex-show-raw-json)
    (define-key map (kbd "i") #'ekilex-show-paradigm-only)
    map)
  "Keymap for `ekilex-mode'.")

(define-derived-mode ekilex-mode special-mode "Ekilex"
  "Major mode for Ekilex dictionary entries."
  (setq buffer-read-only t
        truncate-lines t))

(defun ekilex--show-entry-buffer (word word-id details paradigms)
  "Create and display the main Ekilex dictionary buffer."
  (let* ((defs (ekilex--extract-definitions details))
         (chosen-def (ekilex--choose-definition defs))
         (pos-node (ekilex--find-pos-node details))
         (pos-pair (ekilex--pos-labels-from-node pos-node))
         (pos-code (car pos-pair))
         (pos-value (cdr pos-pair))
         (pos-en (and pos-code (ekilex--pos-english-from-code pos-code)))
         (examples (ekilex--extract-examples details))
         (buf (get-buffer-create "*Ekilex Dictionary*")))
    (with-current-buffer buf
      (ekilex-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        ;; Store state
        (setq ekilex--current-word word
              ekilex--current-word-id word-id
              ekilex--current-details details
              ekilex--current-paradigms paradigms)
        ;; Header
        (insert (propertize (format "%s" word) 'face 'bold))
        (when pos-value
          (insert (format " — %s" pos-value)))
        (when pos-en
          (insert (format " (%s)" pos-en)))
        (insert "\n\n")
        ;; Definition first (Layout: A)
        (insert (propertize "Definitsioon:\n" 'face 'underline))
        (if chosen-def
            (insert (format "  %s\n\n" chosen-def))
          (insert "  (no definition found)\n\n"))
        ;; Examples (if any)
        (when examples
          (insert (propertize "Näited:\n" 'face 'underline))
          (dolist (ex examples)
            (insert (format "  • %s\n" ex)))
          (insert "\n"))
        ;; Paradigm afterwards
        (insert (propertize "Paradigma:\n" 'face 'underline))
        (ekilex--insert-paradigm paradigms)
        ;; Footer help
        (insert (propertize "Keys: q quit, i inflection-only, e raw JSON\n"
                            'face 'italic))
        (goto-char (point-min))))
    (display-buffer buf)))

;;; ---------------------------------------------------------------------------
;;; Public commands
;;; ---------------------------------------------------------------------------

;;;###autoload
(defun ekilex-lookup (word)
  "Look up WORD in Ekilex and show a compact dictionary entry."
  (interactive
   (list (read-string
          "Ekilex lookup: "
          (or (thing-at-point 'word t) ""))))
  (let* ((search-data (ekilex--fetch-json (ekilex--word-search-url word)))
         (first-word (ekilex--first-word-from-search search-data)))
    (unless first-word
      (user-error "No Ekilex results for %s" word))
    (let* ((word-id (alist-get 'wordId first-word))
           (details (ekilex--fetch-json (ekilex--word-details-url word-id)))
           (paradigms (ekilex--fetch-json (ekilex--paradigm-details-url word-id))))
      (ekilex--show-entry-buffer word word-id details paradigms))))

;;;###autoload
(defun ekilex-lookup-at-point ()
  "Look up the word at point in Ekilex."
  (interactive)
  (let ((w (thing-at-point 'word t)))
    (if (and w (not (string-empty-p w)))
        (ekilex-lookup w)
      (call-interactively #'ekilex-lookup))))

;;; ---------------------------------------------------------------------------
;;; Extra views (raw JSON / paradigm-only)
;;; ---------------------------------------------------------------------------

(defun ekilex-show-raw-json ()
  "Show raw Ekilex JSON (search, details, paradigms) for current entry."
  (interactive)
  (unless ekilex--current-word-id
    (user-error "No Ekilex entry in this buffer"))
  (let* ((search (and ekilex--current-word
                      (ekilex--fetch-json
                       (ekilex--word-search-url ekilex--current-word))))
         (details ekilex--current-details)
         (paradigms ekilex--current-paradigms)
         (buf (get-buffer-create "*Ekilex Raw JSON*")))
    (with-current-buffer buf
      (setq buffer-read-only nil)
      (erase-buffer)
      (insert (format "RAW JSON for: %s (ID %s)\n\n"
                      ekilex--current-word ekilex--current-word-id))
      (insert "SEARCH:\n\n")
      (pp search (current-buffer))
      (insert "\nDETAILS:\n\n")
      (pp details (current-buffer))
      (insert "\nPARADIGMS:\n\n")
      (pp paradigms (current-buffer))
      (goto-char (point-min))
      (setq buffer-read-only t))
    (display-buffer buf)))

(defun ekilex-show-paradigm-only ()
  "Show only the inflection paradigm for the current entry."
  (interactive)
  (unless ekilex--current-paradigms
    (user-error "No paradigm data in this buffer"))
  (let ((buf (get-buffer-create "*Ekilex Paradigm*")))
    (with-current-buffer buf
      (ekilex-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Paradigma: %s (ID %s)\n\n"
                        (or ekilex--current-word "?")
                        (or ekilex--current-word-id "?")))
        (ekilex--insert-paradigm ekilex--current-paradigms)))
    (display-buffer buf)))

;;; ---------------------------------------------------------------------------
;;; Debug / dev helper
;;; ---------------------------------------------------------------------------

(defun ekilex-lookup-full-raw (word)
  "Low-level debug: show full raw Ekilex JSON for WORD in one buffer."
  (interactive "sEkilex raw lookup: ")
  (let* ((search (ekilex--fetch-json (ekilex--word-search-url word)))
         (first (ekilex--first-word-from-search search)))
    (unless first
      (user-error "No Ekilex results for %s" word))
    (let* ((id (alist-get 'wordId first))
           (details (ekilex--fetch-json (ekilex--word-details-url id)))
           (paradigms (ekilex--fetch-json (ekilex--paradigm-details-url id)))
           (buf (get-buffer-create "*Ekilex Full Raw*")))
      (with-current-buffer buf
        (setq buffer-read-only nil)
        (erase-buffer)
        (insert (format "WORD: %s (ID %s)\n\n" word id))
        (insert "SEARCH:\n\n")
        (pp search (current-buffer))
        (insert "\nDETAILS:\n\n")
        (pp details (current-buffer))
        (insert "\nPARADIGMS:\n\n")
        (pp paradigms (current-buffer))
        (goto-char (point-min))
        (setq buffer-read-only t))
      (display-buffer buf))))

(provide 'ekilex)

;;; ekilex.el ends here

