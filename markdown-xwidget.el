;;; markdown-xwidget.el --- Markdown preview with xwidgets  -*- lexical-binding: t; -*-

;; Author: Chris Clark <cfclrk@gmail.com>
;; Version: 0.1
;; Package-Requires: ((emacs "30.2") (markdown-mode "2.5") (f "0.20.0") (ht "2.4") (mustache "0.24"))
;; Keywords: convenience tools
;; URL: https://github.com/cfclrk/markdown-xwidget

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; See documentation at https://github.com/cfclrk/markdown-xwidget

;;; Code:

(require 'url-util)
(require 'xwidget)
(require 'markdown-mode)
(require 'mustache)
(require 'ht)
(require 'f)

;;;; Variables

(defconst markdown-xwidget-directory
  (file-name-directory (if load-in-progress
                           load-file-name
                         (buffer-file-name)))
  "The package directory of markdown-xwidget.")

(defgroup markdown-xwidget nil
  "Markdown preview using xwidgets."
  :group 'markdown-xwidget
  :prefix "markdown-xwidget-")

(defcustom markdown-xwidget-github-theme
  (if (eq (frame-parameter nil 'background-mode) 'dark)
      "dark"
    "light")
  "The GitHub CSS theme to use."
  :type '(choice
          (const "light")
          (const "light-colorblind")
          (const "light-high-contrast")
          (const "light-tritanopia")
          (const "dark")
          (const "dark-dimmed")
          (const "dark-colorblind")
          (const "dark-high-contrast")
          (const "dark-tritanopia"))
  :group 'markdown-xwidget)

(defcustom markdown-xwidget-code-block-theme
  "github"
  "The highlight.js CSS theme to use in code blocks.
The highlight.js themes are defined here:
https://github.com/highlightjs/highlight.js/tree/main/src/styles"
  :type 'string)

(defcustom markdown-xwidget-mermaid-theme
  "default"
  "The mermaid theme to use in mermaid diagrams.
Mermaid themes are enumerated here:
https://mermaid-js.github.io/mermaid/#/theming?id=deployable-themes"
  :type '(choice
          (const "base")
          (const "forest")
          (const "dark")
          (const "default")
          (const "neutral"))
  :group 'markdown-xwidget)

(defcustom markdown-xwidget-command
  nil
  "An executable program to turn markdown into HTML.
If nil, the value of `markdown-command' will be used."
  :type '(string :tag "Shell command")
  :group 'markdown-xwidget)

(defvar markdown-xwidget-preview-mode nil
  "Sentinel variable for command `markdown-xwidget-preview-mode'.")

;;;; Functions

(defun markdown-xwidget-resource (rel-path)
  "Return the absolute path for REL-PATH.
REL-PATH is a path relative to the resources/ directory in this
project."
  (expand-file-name (f-join "resources/" rel-path) markdown-xwidget-directory))

(defun markdown-xwidget-github-css-path (theme-name)
  "Return the absolute path to the github THEME-NAME file."
  (markdown-xwidget-resource (concat "github_css/" theme-name ".css")))

(defun markdown-xwidget-highlightjs-css-path (theme-name)
  "Return the absolute path to the highlight.js THEME-NAME file."
  (markdown-xwidget-resource (concat "highlight_css/" theme-name ".css")))

;;;; markdown-xhtml-header-content

(defun markdown-xwidget-header-html (mermaid-theme)
  "Return header HTML with all js and MERMAID-THEME templated in.
Meant for use with `markdown-xhtml-header-content'."
  (let ((context
         (ht ("highlight-js"  (markdown-xwidget-resource "highlight.min.js"))
             ("mermaid-js"    (markdown-xwidget-resource "mermaid.min.js"))
             ("mathjax-js"    (markdown-xwidget-resource "tex-mml-chtml.js"))
             ("mermaid-theme" mermaid-theme)))
        (html-template
         (f-read-text (markdown-xwidget-resource "header.html"))))

    ;; Render the HTML from a mustache template
    (mustache-render html-template context)))

;;;; Minor mode

(defvar-local markdown-xwidget--html-file nil
  "The temporary file holding the rendered HTML for this buffer.
It is created when `markdown-xwidget-preview-mode' is enabled, and
deleted when the mode is disabled.")

(defvar-local markdown-xwidget--preview-buffer nil
  "The xwidget-webkit buffer showing the preview of this buffer.")

(defun markdown-xwidget--base-tag ()
  "Return a <base> tag pointing at this buffer's directory.
The HTML is written to a temporary directory, so this makes relative
links and images in the markdown resolve as if the HTML were next to
the markdown file."
  (format "<base href=\"%s\" />\n"
          (url-encode-url
           (concat "file://" (expand-file-name default-directory)))))

(defun markdown-xwidget--render (file)
  "Render the current markdown buffer to a standalone HTML FILE.
The `markdown-mode' variables that control rendering are bound only
while rendering, so no buffer's settings are changed."
  (let ((css-paths (list (markdown-xwidget-github-css-path
                          markdown-xwidget-github-theme)
                         (markdown-xwidget-highlightjs-css-path
                          markdown-xwidget-code-block-theme)))
        (header (concat (markdown-xwidget--base-tag)
                        (markdown-xwidget-header-html
                         markdown-xwidget-mermaid-theme)))
        (title (file-name-nondirectory buffer-file-name))
        (output (generate-new-buffer " *markdown-xwidget-output*" t)))
    (unwind-protect
        (progn
          ;; `markdown' reads `markdown-command' in this buffer, and
          ;; renders only the region if one is active.
          (let ((markdown-command (or markdown-xwidget-command
                                      markdown-command))
                (mark-active nil))
            (markdown (buffer-name output)))
          (with-current-buffer output
            ;; `markdown-add-xhtml-header-and-footer' reads these in
            ;; the output buffer, which is ours and short-lived.
            (setq-local markdown-css-paths css-paths)
            (setq-local markdown-xhtml-header-content header)
            (unless (markdown-output-standalone-p)
              (markdown-add-xhtml-header-and-footer title))
            (write-region nil nil file nil 'silent)))
      (kill-buffer output))))

(defun markdown-xwidget--show (file)
  "Show FILE in this buffer's xwidget-webkit preview.
Create the preview buffer if there is no live one."
  (let ((uri (concat "file://" file)))
    (if (buffer-live-p markdown-xwidget--preview-buffer)
        (xwidget-webkit-goto-uri
         (with-current-buffer markdown-xwidget--preview-buffer
           (xwidget-at (point-min)))
         uri)
      (let ((preview (save-window-excursion
                       (xwidget-webkit-new-session uri)
                       xwidget-webkit-last-session-buffer)))
        ;; This xwidget is ours, so don't ask before killing it.
        (set-xwidget-query-on-exit-flag
         (with-current-buffer preview (xwidget-at (point-min)))
         nil)
        (setq markdown-xwidget--preview-buffer preview)
        (markdown-display-buffer-other-window preview)))))

(defun markdown-xwidget--refresh ()
  "Re-render this buffer and update its preview."
  (markdown-xwidget--render markdown-xwidget--html-file)
  (markdown-xwidget--show markdown-xwidget--html-file))

(defun markdown-xwidget--after-save ()
  "Refresh the preview, reporting errors as messages.
Added buffer-locally to `after-save-hook'."
  (with-demoted-errors "markdown-xwidget: %S"
    (markdown-xwidget--refresh)))

(defun markdown-xwidget--cleanup ()
  "Remove this buffer's preview buffer, temporary file, and hooks.
This is safe to call even if the mode was never set up."
  (remove-hook 'after-save-hook #'markdown-xwidget--after-save t)
  (remove-hook 'kill-buffer-hook #'markdown-xwidget--cleanup t)
  (when (buffer-live-p markdown-xwidget--preview-buffer)
    (kill-buffer markdown-xwidget--preview-buffer))
  (when (and markdown-xwidget--html-file
             (file-exists-p markdown-xwidget--html-file))
    (delete-file markdown-xwidget--html-file))
  (kill-local-variable 'markdown-xwidget--preview-buffer)
  (kill-local-variable 'markdown-xwidget--html-file))

(defun markdown-xwidget--delete-all-html-files ()
  "Delete the temporary HTML files of all buffers.
Added to `kill-emacs-hook', so that no temporary files are left behind."
  (dolist (buffer (buffer-list))
    (let ((file (buffer-local-value 'markdown-xwidget--html-file buffer)))
      (when (and file (file-exists-p file))
        (delete-file file)))))

(defun markdown-xwidget-preview-mode--enable ()
  "Enable `markdown-xwidget-preview-mode'.
Render the buffer to a temporary HTML file, show it with xwidget-webkit,
and re-render it every time the buffer is saved.  If the mode is already
enabled, just re-render and show the preview."
  (unless (featurep 'xwidget-internal)
    (setq markdown-xwidget-preview-mode nil)
    (user-error "This Emacs does not support xwidgets!"))
  (unless buffer-file-name
    (setq markdown-xwidget-preview-mode nil)
    (user-error "Buffer %s does not visit a file" (buffer-name)))
  (unless markdown-xwidget--html-file
    (setq markdown-xwidget--html-file
          (make-temp-file "markdown-xwidget-" nil ".html")))
  (add-hook 'after-save-hook #'markdown-xwidget--after-save nil t)
  (add-hook 'kill-buffer-hook #'markdown-xwidget--cleanup nil t)
  (add-hook 'kill-emacs-hook #'markdown-xwidget--delete-all-html-files)
  (markdown-xwidget--after-save))

;;;###autoload
(define-minor-mode markdown-xwidget-preview-mode
  "Preview the current markdown buffer with xwidget-webkit.
The buffer is rendered to a temporary HTML file, which is shown in
another window and re-rendered every time the buffer is saved.  No
`markdown-mode' settings are changed, and no file is created next to
the markdown file.  Disabling the mode kills the preview and deletes
the temporary file."
  :lighter " MD-Xwidget"
  (if markdown-xwidget-preview-mode
      (markdown-xwidget-preview-mode--enable)
    (markdown-xwidget--cleanup)))

(provide 'markdown-xwidget)
;;; markdown-xwidget.el ends here
