;;; nateeag-keybindings.el --- My custom keybindings. -*- lexical-binding: t; -*-

;;; Author: Nate Eagleson
;;; Version: 0.0.1
;;; Package-Requires ((hydra "0.15.0"))

;;; Commentary:

;; A very rough cut at using hydra to manage keybindings.
;;
;; It shows how to nest hydras, and that's all I'm looking for at the moment.

;;; Code:

;; TODO: Is there a cleaner way to ensure required libraries are loaded at compile time?
;;
;;
(eval-when-compile
  (require 'hydra)
  (require 'consult)
  (require 'ast-grep)
  (require 'magit)
  (require 'git-gutter)
  (require 'git-link)
  (require 'consult-project-extra)
  (require 'evil-integration))

;; Exists mainly because keybindings I don't use as often I sometimes
;; forget. Having a visual orientation to what's available helps me
;; avoid that.
(defhydra nateeag/keybindings (:exit t)
  "My custom keybindings"

  ("e" (nateeag/hydras/elisp/body) "Emacs Lisp")
  ("b" (nateeag/hydras/buffers/body) "General buffer / file operations")
  ;; Bound to g for obvious historical reasons, but might someday grow
  ;; beyond strictly working with Git.
  ("g" (nateeag/hydras/vcs/body) "Version control")
  ("j" (nateeag/hydras/jump/body) "Visual jump")
  ("p" (nateeag/hydras/projects/body) "Projects")
  ("u" (nateeag/hydras/urls/body) "URLs")

  ;; A little easier on the hands than M-x.
  ("x" execute-extended-command "Run command")
  )

(defhydra nateeag/hydras/buffers (:exit t)
  "Buffer / file ops"
  ("b" consult-buffer "Switch buffers")
  ("f" find-file "Open file")
  ("l" consult-line "Find line(s) in buffer")
  ("w" save-buffer "Save current buffer"))

(defhydra nateeag/hydras/elisp (:exit t)
  "Elisp operations"
  ("e" eval-buffer "Eval full buffer")
  ("d" eval-defun "Eval current defun")
  ("s" eval-last-sexp "Eval preceding sexp"))

(defhydra nateeag/hydras/projects (:exit t)
  "Project ops"
  ("p" project-switch-project "Change project")
  ("b" consult-project-extra-find "Change buffer / open file")
  ("s" consult-ripgrep "Search in project")
  ("a" ast-grep-project "Seach in project - ast-grep")
  ("y" (nateeag/hydras/project-yank/body) "Copy project info"))

;; TODO: Move this to a utils file, or find an existing package with it.
(defun nateeag/project-buffer-file-name ()
  (let* ((abs-file-path (buffer-file-name))
	 (project-root (expand-file-name (project-root (project-current))))
	 (prefix-length (length project-root))
	 (rel-file-path (substring abs-file-path prefix-length (length
								abs-file-path))))
    rel-file-path))

(defun nateeag/yank-project-buffer-file-name ()
  (interactive)
  (kill-new (nateeag/project-buffer-file-name)))

(defhydra nateeag/hydras/project-yank (:exit t)
  "Copy project info"
  ("f" nateeag/yank-project-buffer-file-name "Project-rel path to buffer"))

(defhydra nateeag/hydras/vcs (:exit t)
  "Version control shortcuts"
  ("b" magit-blame "See line history.")
  ("g" magit-status "Current project's status.")
  ("h" (nateeag/hydras/vcs/hyperlink/body) "Hyperlinks")
  ("n" git-gutter:next-hunk "Next change.")
  ("p" git-gutter:previous-hunk "Last change.")
  ("r" git-gutter:revert-hunk "Revert change."))

(defhydra nateeag/hydras/vcs/hyperlink (:exit t)
  "Version control links"
  ("f" git-link "Link to current file.")
  ("c" git-link-commit "Link to commit at point."))

(defhydra nateeag/hydras/urls (:exit t)
  "URLs"
  ("u" browse-url-at-point "Open URL in browser"))

(defhydra nateeag/hydras/jump (:exit t)
  "Jump!"
  ("w" evil-avy-goto-word-1 "Jump to word by initial character."))

(provide 'nateeag-keybindings)
;;; nateeag-keybindings.el ends here
