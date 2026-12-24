;;; test-ellama-context.el --- Ellama context tests -*- lexical-binding: t; package-lint-main-file: "../ellama.el"; -*-

;; Copyright (C) 2023-2026  Free Software Foundation, Inc.

;; Author: Sergey Kostyaev <sskostyaev@gmail.com>

;; This file is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; Ellama context tests.
;;

;;; Code:

(require 'ellama-context)
(require 'ert)

(ert-deftest test-ellama-context-element-format-buffer-markdown ()
  (let ((element (ellama-context-element-buffer :name "*scratch*")))
    (should (equal "```emacs-lisp\n(display-buffer \"*scratch*\")\n```\n"
                   (ellama-context-element-format element 'markdown-mode)))))

(ert-deftest test-ellama-context-element-format-buffer-org-mode ()
  (let ((element (ellama-context-element-buffer :name "*scratch*")))
    (should (equal "[[elisp:(display-buffer \"*scratch*\")][*scratch*]]"
                   (ellama-context-element-format element 'org-mode)))))

(ert-deftest test-ellama-context-element-format-file-markdown ()
  (let ((element (ellama-context-element-file :name "LICENSE")))
    (should (equal "[LICENSE](<LICENSE>)"
                   (ellama-context-element-format element 'markdown-mode)))))

(ert-deftest test-ellama-context-element-format-file-org-mode ()
  (let ((element (ellama-context-element-file :name "LICENSE")))
    (should (equal "[[file:LICENSE][LICENSE]]"
                   (ellama-context-element-format element 'org-mode)))))

(ert-deftest test-ellama-context-element-format-image-markdown ()
  (let ((element (ellama-context-element-image-file
                  :name "/tmp/image.png")))
    (should (equal "[image.png](</tmp/image.png>)"
                   (ellama-context-element-format
                    element 'markdown-mode)))))

(ert-deftest test-ellama-context-element-format-image-org-mode ()
  (let ((element (ellama-context-element-image-file
                  :name "/tmp/image.png")))
    (should (equal "[[file:/tmp/image.png][image.png]]"
                   (ellama-context-element-format element 'org-mode)))))

(ert-deftest test-ellama-context-element-format-audio-markdown ()
  (let ((element (ellama-context-element-audio-file
                  :name "/tmp/audio.wav")))
    (should (equal "[audio.wav](</tmp/audio.wav>)"
                   (ellama-context-element-format
                    element 'markdown-mode)))))

(ert-deftest test-ellama-context-element-format-audio-org-mode ()
  (let ((element (ellama-context-element-audio-file
                  :name "/tmp/audio.wav")))
    (should (equal "[[file:/tmp/audio.wav][audio.wav]]"
                   (ellama-context-element-format element 'org-mode)))))

(ert-deftest test-ellama-context-element-format-info-node-markdown ()
  (let ((element (ellama-context-element-info-node :name "(dir)Top")))
    (should (equal "```emacs-lisp\n(info \"(dir)Top\")\n```\n"
                   (ellama-context-element-format element 'markdown-mode)))))

(ert-deftest test-ellama-context-element-format-info-node-org-mode ()
  (let ((element (ellama-context-element-info-node :name "(dir)Top")))
    (should (equal "[[(dir)Top][(dir)Top]]"
                   (ellama-context-element-format element 'org-mode)))))

(ert-deftest test-ellama-context-element-format-text-markdown ()
  (let ((element (ellama-context-element-text :content "123")))
    (should (equal "123" (ellama-context-element-format element 'markdown-mode)))))

(ert-deftest test-ellama-context-element-format-text-org-mode ()
  (let ((element (ellama-context-element-text :content "123")))
    (should (equal "123" (ellama-context-element-format element 'org-mode)))))

(ert-deftest test-ellama-context-element-format-webpage-quote-disabled-markdown ()
  (let ((element (ellama-context-element-webpage-quote :name "test name" :url "https://example.com/" :content "1\n\n2"))
        (ellama-show-quotes nil))
    (should (string-match "\\[test name\\](https://example.com/):\n```emacs-lisp\n(display-buffer \"\\*ellama-quote-.+\\*\")\n```\n" (ellama-context-element-format element 'markdown-mode)))))

(ert-deftest test-ellama-context-element-format-webpage-quote-enabled-markdown ()
  (let ((element (ellama-context-element-webpage-quote :name "test name" :url "https://example.com/" :content "1\n\n2"))
        (ellama-show-quotes t))
    (should (equal "[test name](https://example.com/):\n> 1\n> \n> 2\n\n"
                   (ellama-context-element-format element 'markdown-mode)))))

(ert-deftest test-ellama-context-element-format-webpage-quote-disabled-org-mode ()
  (let ((element (ellama-context-element-webpage-quote :name "test name" :url "https://example.com/" :content "1\n\n2"))
        (ellama-show-quotes nil))
    (should (string-match "\\[\\[https://example.com/\\]\\[test name\\]\\] \\[\\[elisp:(display-buffer \"\\*ellama-quote-.+\\*\")\\]\\[show\\]\\]" (ellama-context-element-format element 'org-mode)))))

(ert-deftest test-ellama-context-element-format-webpage-quote-enabled-org-mode ()
  (let ((element (ellama-context-element-webpage-quote :name "test name" :url "https://example.com/" :content "1\n\n* 2"))
        (ellama-show-quotes t))
    (should (equal "[[https://example.com/][test name]]:
#+BEGIN_QUOTE
1

 * 2
#+END_QUOTE
"
                   (ellama-context-element-format element 'org-mode)))))

(ert-deftest test-ellama-context-element-format-info-node-quote-disabled-markdown ()
  (let ((element (ellama-context-element-info-node-quote :name "(emacs)Top" :content "1\n\n2"))
        (ellama-show-quotes nil))
    (should (string-match "```emacs-lisp\n(info \"(emacs)Top\")\n```\nshow:\n```emacs-lisp\n(display-buffer \"\\*ellama-quote-.+\\*\")\n```\n" (ellama-context-element-format element 'markdown-mode)))))

(ert-deftest test-ellama-context-element-format-info-node-quote-enabled-markdown ()
  (let ((element (ellama-context-element-info-node-quote :name "(emacs)Top" :content "1\n\n2"))
        (ellama-show-quotes t))
    (should (equal "```emacs-lisp\n(info \"(emacs)Top\")\n```\n> 1\n> \n> 2\n\n"
                   (ellama-context-element-format element 'markdown-mode)))))

(ert-deftest test-ellama-context-element-format-info-node-quote-disabled-org-mode ()
  (let ((element (ellama-context-element-info-node-quote :name "(emacs)Top" :content "1\n\n2"))
        (ellama-show-quotes nil))
    (should (string-match "\\[\\[(emacs)Top\\]\\[(emacs)Top\\]\\] \\[\\[elisp:(display-buffer \"\\*ellama-quote-.+\\*\")\\]\\[show\\]\\]" (ellama-context-element-format element 'org-mode)))))

(ert-deftest test-ellama-context-element-format-info-node-quote-enabled-org-mode ()
  (let ((element (ellama-context-element-info-node-quote :name "(emacs)Top" :content "1\n\n* 2"))
        (ellama-show-quotes t))
    (should (equal "[[(emacs)Top][(emacs)Top]]:\n#+BEGIN_QUOTE\n1\n\n * 2\n#+END_QUOTE\n"
                   (ellama-context-element-format element 'org-mode)))))

(ert-deftest test-ellama-context-element-format-file-quote-disabled-markdown ()
  (let ((element (ellama-context-element-file-quote :path "/tmp/test.txt" :content "1\n\n2"))
        (ellama-show-quotes nil))
    (should (string-match "\\[/tmp/test.txt\\](/tmp/test.txt):\n```emacs-lisp\n(display-buffer \"\\*ellama-quote-.+\\*\")" (ellama-context-element-format element 'markdown-mode)))))

(ert-deftest test-ellama-context-element-format-file-quote-enabled-markdown ()
  (let ((element (ellama-context-element-file-quote :path "/tmp/test.txt" :content "1\n\n2"))
        (ellama-show-quotes t))
    (should (equal "[/tmp/test.txt](/tmp/test.txt):\n> 1\n> \n> 2\n\n"
                   (ellama-context-element-format element 'markdown-mode)))))

(ert-deftest test-ellama-context-element-format-file-quote-disabled-org-mode ()
  (let ((element (ellama-context-element-file-quote :path "/tmp/test.txt" :content "1\n\n2"))
        (ellama-show-quotes nil))
    (should (string-match "\\[\\[/tmp/test.txt\\]\\[/tmp/test.txt\\]\\] \\[\\[elisp:(display-buffer \"\\*ellama-quote-.+\\*\")\\]\\[show\\]\\]" (ellama-context-element-format element 'org-mode)))))

(ert-deftest test-ellama-context-element-format-file-quote-enabled-org-mode ()
  (let ((element (ellama-context-element-file-quote :path "/tmp/test.txt" :content "1\n\n* 2"))
        (ellama-show-quotes t))
    (should (equal "[[/tmp/test.txt][/tmp/test.txt]]:
#+BEGIN_QUOTE
1

 * 2
#+END_QUOTE
"
                   (ellama-context-element-format element 'org-mode)))))

(ert-deftest test-ellama-context-element-extract-buffer ()
  (with-temp-buffer
    (insert "123")
    (let ((element (ellama-context-element-buffer :name (buffer-name))))
      (should (equal "123" (ellama-context-element-extract element))))))

(ert-deftest test-ellama-context-element-buffer-tracks-rename ()
  (let ((buf (generate-new-buffer "PostsController.php")))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (insert "<?php class PostsController {}"))
          (let ((element (ellama-context-element-buffer :name (buffer-name buf))))
            (with-current-buffer buf
              (rename-buffer "PostsController.php<Controller>" t))
            (let ((new-name (buffer-name buf)))
              (should (equal "<?php class PostsController {}"
                             (ellama-context-element-extract element)))
              (should (equal new-name
                             (ellama-context-element-display element)))
              (should (equal (format "```emacs-lisp\n(display-buffer \"%s\")\n```\n"
                                     new-name)
                             (ellama-context-element-format element 'markdown-mode)))
              (should (equal (format "[[elisp:(display-buffer \"%s\")][%s]]"
                                     new-name new-name)
                             (ellama-context-element-format element 'org-mode))))))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(ert-deftest test-ellama-context-buffer-uniquify-rename-and-status-line ()
  (require 'uniquify)
  (let* ((tmp-dir (make-temp-file "ellama-ctx-uniquify-" t))
         (ctrl-dir (expand-file-name "Controller" tmp-dir))
         (admin-dir (expand-file-name "Admin" ctrl-dir))
         (file1 (expand-file-name "PostsController.php" ctrl-dir))
         (file2 (expand-file-name "PostsController.php" admin-dir))
         (ellama-context-global nil)
         (ellama-context-ephemeral nil)
         (ellama-context-posframe-enabled nil)
         (uniquify-buffer-name-style 'post-forward-angle-brackets)
         buf1 buf2)
    (make-directory admin-dir t)
    (with-temp-file file1
      (insert "controller-v1"))
    (with-temp-file file2
      (insert "admin-controller-v2"))
    (unwind-protect
        (progn
          (setq buf1 (find-file-noselect file1))
          (let ((orig-name (buffer-name buf1)))
            (ellama-context-add-buffer orig-name)
            (should (string-match-p (regexp-quote orig-name)
                                    (ellama-context-line)))
            (setq buf2 (find-file-noselect file2))
            (let ((renamed (buffer-name buf1)))
              (should-not (equal orig-name renamed))
              (should (equal "Context:\ncontroller-v1\n\nExplain"
                             (ellama-context-prompt-with-context "Explain")))
              (should (string-match-p (regexp-quote renamed)
                                      (ellama-context-line)))
              ;; Re-adding the same renamed buffer must not duplicate it.
              (ellama-context-add-buffer renamed)
              (should (= 1 (length ellama-context-global)))
              ;; Removing by current display name removes the renamed buffer.
              (ellama-context--element-remove-by-name renamed)
              (should (null ellama-context-global)))))
      (when (buffer-live-p buf1)
        (kill-buffer buf1))
      (when (buffer-live-p buf2)
        (kill-buffer buf2))
      (delete-directory tmp-dir t))))

(ert-deftest test-ellama-context-line-and-killed-buffer ()
  (let ((buf (generate-new-buffer "ellama-killed-buf-test"))
        (ellama-context-global nil)
        (ellama-context-ephemeral nil)
        (ellama-context-posframe-enabled nil)
        other-buf)
    (unwind-protect
        (progn
          (with-current-buffer buf
            (insert "original"))
          (let ((orig-name (buffer-name buf)))
            (ellama-context-add-buffer buf)
            (kill-buffer buf)
            ;; Status line and display must not error for killed buffers.
            (should (stringp (ellama-context-element-display
                              (car ellama-context-global))))
            (should (stringp (ellama-context-line)))
            ;; A new unrelated buffer with the same name must not be read.
            (setq other-buf (get-buffer-create orig-name))
            (with-current-buffer other-buf
              (insert "unrelated"))
            (should-error (ellama-context-element-extract
                           (car ellama-context-global)))))
      (when (buffer-live-p buf)
        (kill-buffer buf))
      (when (buffer-live-p other-buf)
        (kill-buffer other-buf)))))

(ert-deftest test-ellama-context-element-extract-file ()
  (let* ((filename (expand-file-name "LICENSE" (locate-dominating-file "." ".git")))
         (element (ellama-context-element-file :name filename)))
    (should (string-match "GNU GENERAL PUBLIC LICENSE"
                          (ellama-context-element-extract element)))))

(ert-deftest test-ellama-context-element-extract-info-node ()
  (let ((element (ellama-context-element-info-node :name "(dir)Top")))
    (should (string-match "This" (ellama-context-element-extract element)))))

(ert-deftest test-ellama-context-element-extract-text ()
  (let ((element (ellama-context-element-text :content "123")))
    (should (string-match "123" (ellama-context-element-extract element)))))

(ert-deftest test-ellama-context-element-extract-webpage-quote ()
  (let ((element (ellama-context-element-webpage-quote :content "123")))
    (should (equal "123" (ellama-context-element-extract element)))))

(ert-deftest test-ellama-context-element-extract-info-node-quote ()
  (let ((element (ellama-context-element-info-node-quote :content "123")))
    (should (equal "123" (ellama-context-element-extract element)))))

(ert-deftest test-ellama-context-element-extract-file-quote ()
  (let ((element (ellama-context-element-file-quote :content "123")))
    (should (equal "123" (ellama-context-element-extract element)))))

(ert-deftest test-ellama-context-element-display-buffer ()
  (with-temp-buffer
    (let ((element (ellama-context-element-buffer :name (buffer-name))))
      (should (equal (buffer-name) (ellama-context-element-display element))))))

(ert-deftest test-ellama-context-element-display-file ()
  (let* ((filename (expand-file-name "LICENSE" (locate-dominating-file "." ".git")))
         (element (ellama-context-element-file :name filename)))
    (should (equal (file-name-nondirectory filename) (ellama-context-element-display element)))))

(ert-deftest test-ellama-context-element-display-image ()
  (let ((element (ellama-context-element-image-file
                  :name "/tmp/image.png")))
    (should (equal "image.png" (ellama-context-element-display element)))))

(ert-deftest test-ellama-context-element-display-audio ()
  (let ((element (ellama-context-element-audio-file
                  :name "/tmp/audio.wav")))
    (should (equal "audio.wav" (ellama-context-element-display element)))))

(ert-deftest test-ellama-context-element-display-info-node ()
  (let ((element (ellama-context-element-info-node :name "(dir)Top")))
    (should (equal "(info \"(dir)Top\")" (ellama-context-element-display element)))))

(ert-deftest test-ellama-context-element-display-text ()
  (let ((element (ellama-context-element-text :content "123")))
    (should (equal "\"123...\"" (ellama-context-element-display element)))))

(ert-deftest test-ellama-context-element-display-webpage-quote ()
  (let ((element (ellama-context-element-webpage-quote :name "Example" :url "http://example.com" :content "123")))
    (should (equal "Example" (ellama-context-element-display element)))))

(ert-deftest test-ellama-context-element-display-info-node-quote ()
  (let ((element (ellama-context-element-info-node-quote :name "Example" :content "123")))
    (should (equal "(info \"Example\")" (ellama-context-element-display element)))))

(ert-deftest test-ellama-context-element-display-file-quote ()
  (let ((element (ellama-context-element-file-quote :path "/path/to/file" :content "123")))
    (should (equal "file" (ellama-context-element-display element)))))

(ert-deftest test-ellama-context-element-extract-buffer-quote ()
  (with-temp-buffer
    (insert "123")
    (let ((element (ellama-context-element-buffer-quote :name (buffer-name) :content "123")))
      (should (equal "123" (ellama-context-element-extract element))))))

(ert-deftest test-ellama-context-element-display-buffer-quote ()
  (with-temp-buffer
    (let ((element (ellama-context-element-buffer-quote :name (buffer-name) :content "123")))
      (should (equal (buffer-name) (ellama-context-element-display element))))))

(ert-deftest test-ellama-context-prompt-with-context-clears-ephemeral ()
  (let ((ellama-context-global
         (list (ellama-context-element-text :content "global")))
        (ellama-context-ephemeral
         (list (ellama-context-element-text :content "ephemeral"))))
    (should (equal (ellama-context-prompt-with-context "Prompt")
                   "Context:\nglobal\nephemeral\n\nPrompt"))
    (should (null ellama-context-ephemeral))
    (should (equal (mapcar #'ellama-context-element-extract
                           ellama-context-global)
                   '("global")))))

(ert-deftest test-ellama-context-media-collects-image-files ()
  (let ((ellama-context-global
         (list (ellama-context-element-image-file
                :name "/tmp/global.png")))
        (ellama-context-ephemeral
         (list (ellama-context-element-image-file
                :name "/tmp/ephemeral.png"))))
    (should (equal (ellama-context-media)
                   '("/tmp/global.png" "/tmp/ephemeral.png")))))

(ert-deftest test-ellama-context-media-collects-audio-files ()
  (let ((ellama-context-global
         (list (ellama-context-element-audio-file
                :name "/tmp/global.wav")))
        (ellama-context-ephemeral
         (list (ellama-context-element-audio-file
                :name "/tmp/ephemeral.wav"))))
    (should (equal (ellama-context-media)
                   '("/tmp/global.wav" "/tmp/ephemeral.wav")))))

(ert-deftest test-ellama-context-stop-audio-recording-adds-file ()
  (let ((ellama-audio-context-default-scope 'ephemeral)
        added)
    (cl-letf (((symbol-function 'ellama-stop-audio-recording)
               (lambda () "/tmp/audio.wav"))
              ((symbol-function 'ellama-context-add-audio-file)
               (lambda (file-name &optional ephemeral)
                 (setq added (list file-name ephemeral)))))
      (ellama-context-stop-audio-recording))
    (should (equal added '("/tmp/audio.wav" t)))))

(provide 'test-ellama-context)

;;; test-ellama-context.el ends here
