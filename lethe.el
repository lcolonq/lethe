;;; lethe --- don't forget! -*- lexical-binding: t; -*-
;;; Commentary:
;; lethe is a note-taking tool/personal wiki that lives in a single Org file.
;; Basically, it's something like org-roam, but just the way I like it.
;;; Code:
;;;; Dependencies
(require 'dash)
(require 's)
(require 'cl-lib)
(require 'org)
(require 'ol)
(require 'nadvice)

;;;; Types
(cl-defstruct (lethe/context (:constructor lethe/context-make))
  "A note context - a single Org file."
  name
  path)
(cl-defstruct (lethe/entry (:constructor lethe/entry-make))
  "An entry/note - a level 1 heading within a context Org file.
Invalidated upon any change to the context!"
  title
  tags
  pos)

;;;; Configuration
(defcustom lethe/contexts
  (list
    (lethe/context-make :name "public" :path "~/notes/public.org")
    (lethe/context-make :name "private" :path "~/notes/private.org.gpg"))
  "Paths to note files."
  :type '(list lethe/context)
  :group 'lethe)

;;;; Buffer-local state
(defvar-local lethe//local-context-name nil
  "The name of the context associated with the current buffer.")
(defvar-local lethe//local-entry-title nil
  "The name of the entry associated with the current buffer.")

;;;; Minor mode for note buffers
(define-minor-mode lethe/note-mode
  "Minor mode for notes.")
(defun lethe/advice--org-toggle-link-display (old &rest r)
  "Advice around OLD passing R."
  ;; TODO: this only works right now if the context buffer is also visible onscreen?
  ;; probably some nonsense happening deep inside font-lock :(
  (if-let* ( (_ lethe/note-mode)
             (buf (lethe/context-buffer (lethe/context-by-name lethe//local-context-name))))
    (with-current-buffer buf (apply old r))
    (apply old r)))
(advice-add #'org-toggle-link-display :around #'lethe/advice--org-toggle-link-display)

;;;; Querying notes
(defun lethe/context-buffer (ctx)
  "Return the Org buffer for CTX."
  (when ctx
    (-when-let (path (lethe/context-path ctx))
      (find-file-noselect path))))
(defun lethe/context-by-name (cnm)
  "Return the context named CNM."
  (--find (and (lethe/context-p it) (s-equals? cnm (lethe/context-name it))) lethe/contexts))
(defun lethe/context-all-entries (ctx)
  "Return all entries in CTX."
  (-when-let (buf (lethe/context-buffer ctx))
    (let ((ret nil))
      (with-current-buffer buf
        (save-excursion ;; we could use org-map-entries for this, but it is sadly much slower
          (widen)
          (goto-char (point-min))
          (while (re-search-forward (rx line-start "* ") nil t)
            (-let [(lvl _ _ _ hl tags) (org-heading-components)]
              (when (= lvl 1)
                (push
                  (lethe/entry-make
                    :title hl
                    :tags tags
                    :pos (point))
                  ret))))))
      ret)))
(defun lethe/context-find-entry (ctx title)
  "Return the entry in CTX with TITLE."
  (--find (s-equals? title (lethe/entry-title it)) (lethe/context-all-entries ctx)))
(defun lethe/context-entry-buffer (ctx ent)
  "Return an indirect buffer for CTX to ENT."
  (when-let*
    ( (_ (and ctx (lethe/context-p ctx)))
      (_ (and ent (lethe/entry-p ent)))
      (buf (lethe/context-buffer ctx))
      (nm (format "*lethe %s: %s*" (lethe/context-name ctx) (lethe/entry-title ent)))
      (ret (if-let* ((b (get-buffer nm))) b (make-indirect-buffer buf nm t))))
    (with-current-buffer ret
      (lethe/note-mode)
      (setq-local lethe//local-context-name (lethe/context-name ctx))
      (setq-local lethe//local-entry-title (lethe/entry-title ent))
      (widen)
      (goto-char (lethe/entry-pos ent)) ;; jump to the headline
      (org-narrow-to-subtree) ;; narrow the buffer to this entry
      (forward-line 1))
    ret)) ;; move to the first non-headline line
(defun lethe/context-switch-to-entry-buffer (ctx ent)
  "Select the buffer for ENT in CTX."
  (when-let* ( (_ (and ctx (lethe/context-p ctx)))
               (_ (and ent (lethe/entry-p ent)))
               (buf (lethe/context-entry-buffer ctx ent)))
    (switch-to-buffer buf)))
(defun lethe/context-add-entry (ctx title)
  "Insert a new entry with TITLE into the buffer for CTX."
  (when-let* ( (_ (and ctx (lethe/context-p ctx)))
               (buf (lethe/context-buffer ctx)))
    (with-current-buffer buf
      (goto-char (point-max))
      (unless (bolp) (insert "\n"))
      (let ((p (point)))
        (insert (format "* %s\n\n" title))
        (lethe/entry-make
          :title title
          :tags nil
          :pos p)))))

;;;; Link type
(defun lethe/link-follow (path _)
  "Follow the lethe link at PATH.
PATH should be a context name followed by a colon followed by a topic name."
  (pcase (s-split-up-to ":" path 1)
    (`(,cnm ,title)
      (when-let* ((ctx (lethe/context-by-name cnm)))
        (lethe/context-switch-to-entry-buffer ctx
          (or (lethe/context-find-entry ctx title) (lethe/context-add-entry ctx title)))))
    (_ (message "malformed lethe link: %s" path))))
(defun lethe/link-store (_)
  "Store a link to the current note."
  (when (and lethe/note-mode lethe//local-context-name lethe//local-entry-title)
    (org-link-store-props
      :type "lethe"
      :link (format "lethe:%s:%s" lethe//local-context-name lethe//local-entry-title)
      :description lethe//local-entry-title)))
(org-link-set-parameters
  "lethe"
  :follow #'lethe/link-follow
  :store #'lethe/link-store)

;;;; Interface helpers
(defun lethe/select-context ()
  "Prompt the user for a context name and return the corresponding context."
  (cond
    ((= 1 (length lethe/contexts)) ;; if there's always one context, always return it
      (car lethe/contexts))
    (t ;; otherwise, prompt the user for a context name
      (lethe/context-by-name
        (completing-read
          "context: "
          (-map #'lethe/context-name lethe/contexts)
          nil t)))))
(defun lethe/select-entry (ctx)
  "Prompt the user for an entry title in CTX and return the corresponding entry."
  (let*
    ( (title
        (completing-read
          "title: "
          (-map #'lethe/entry-title (lethe/context-all-entries ctx)))))
    (or (lethe/context-find-entry ctx title) (lethe/context-add-entry ctx title))))

;;;; Interface helpers
(defun lethe/open (&optional ctx)
  "Selet an entry in CTX, creating it if it doesn't exist."
  (interactive)
  (when-let*
    ( (ctx (or ctx (lethe/select-context)))
      (ent (lethe/select-entry ctx)))
    (lethe/context-switch-to-entry-buffer ctx ent)))

(provide 'lethe)
;;; lethe.el ends here
