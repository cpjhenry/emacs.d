;;; kaun-tests.el --- Tests for Kaun -*- lexical-binding: t; -*-

(require 'ert)
(require 'kaun)

(ert-deftest kaun-test-convert ()
  (should (equal
           (kaun--gemtext-to-text
            "# Test\n=> ../about.gmi About\n=> gopher://example.org/1/\n```\n# literal\n=> literal\n```\n"
            "gemini://kaun.ca/users/cpj/20261130.gmi")
           "Test\nAbout\n  gemini://kaun.ca/users/about.gmi\ngopher://example.org/1/\n# literal\n=> literal\n")))

(defmacro kaun-test--trees (&rest body)
  "Evaluate BODY with disposable publication trees."
  `(let* ((root (make-temp-file "kaun-test-" t))
          (kaun-gemini-directory (expand-file-name "gemini/" root))
          (kaun-gopher-directory (expand-file-name "gopher/" root))
          (kaun-gemlog-directory "users/cpj/")
          (kaun-phlog-directory "phlog/")
          (kaun-mirror-start-date "20261130")
          (kaun-gemini-url "gemini://kaun.ca/")
          (kaun-gopher-host "zaibatsu.circumlunar.space")
          (kaun-gopher-port 70)
          (kaun-gopher-selector "/~cpj/")
          (kaun--output-buffer " *kaun-test*"))
     (unwind-protect
         (progn
           (make-directory (expand-file-name kaun-gemlog-directory kaun-gemini-directory) t)
           (make-directory (expand-file-name kaun-phlog-directory kaun-gopher-directory) t)
           ,@body)
       (when (get-buffer kaun--output-buffer) (kill-buffer kaun--output-buffer))
       (delete-directory root t))))

(ert-deftest kaun-test-mirror-preserves-history-and-root ()
  (kaun-test--trees
   (let* ((gemlog (expand-file-name kaun-gemlog-directory kaun-gemini-directory))
          (phlog (expand-file-name kaun-phlog-directory kaun-gopher-directory))
          (old (expand-file-name "20221215.txt" phlog))
          (new (expand-file-name "20261130.txt" phlog))
          (menu (expand-file-name "gophermap" phlog))
          (root-menu (expand-file-name "gophermap" kaun-gopher-directory)))
     (kaun--write-if-changed old "Historical original\n")
     (kaun--write-if-changed root-menu "Editorial root\n")
     (kaun--write-if-changed (expand-file-name "20221215.gmi" gemlog) "# Different old edition\n")
     (kaun--write-if-changed (expand-file-name "20261130.gmi" gemlog) "# New edition\nBody\n")
     (kaun--write-if-changed (expand-file-name "index.gmi" gemlog) "# Not an entry\n")
     (should (= 2 (kaun--mirror kaun-gemini-directory kaun-gopher-directory)))
     (should (equal (kaun--read old) "Historical original\n"))
     (should (equal (kaun--read root-menu) "Editorial root\n"))
     (should (equal (kaun--read new) "New edition\nBody\n"))
     (should (string-match-p (regexp-quote "02026-11-30  New edition\t/~cpj/phlog/20261130.txt\tzaibatsu.circumlunar.space\t70") (kaun--read menu)))
     (should (string-match-p "20261130.txt.*\n.*20221215.txt" (kaun--read menu)))
     (let ((mtime (file-attribute-modification-time (file-attributes new))))
       (should (= 0 (kaun--mirror kaun-gemini-directory kaun-gopher-directory)))
       (should (equal mtime (file-attribute-modification-time (file-attributes new)))))
     (kaun--write-if-changed (expand-file-name "20261130.gmi" gemlog) "# Edited edition\n")
     (should (= 2 (kaun--mirror kaun-gemini-directory kaun-gopher-directory)))
     (should (equal (kaun--read new) "Edited edition\n")))))

(ert-deftest kaun-test-preview-stage-does-not-write-original ()
  (skip-unless (executable-find kaun-rsync-program))
  (kaun-test--trees
   (let* ((source (expand-file-name "users/cpj/20261130.gmi" kaun-gemini-directory))
          (stage (make-temp-file "kaun-stage-test-" t)))
     (unwind-protect
         (progn
           (kaun--write-if-changed source "# Preview\n")
           (let ((copy (kaun--stage-tree kaun-gopher-directory stage)))
             (should (= 2 (kaun--mirror kaun-gemini-directory copy)))
             (should (file-exists-p (expand-file-name "phlog/20261130.txt" copy)))
             (should-not (file-exists-p (expand-file-name "phlog/20261130.txt" kaun-gopher-directory)))
             (should-not (file-exists-p (expand-file-name "phlog/gophermap" kaun-gopher-directory)))))
       (delete-directory stage t)))))

(ert-deftest kaun-test-rsync-policy ()
  (let ((kaun-gemini-delete t) (kaun-gopher-delete nil))
    (let ((gemini (kaun--rsync-args 'gemini "/tmp/gemini/" t))
          (gopher (kaun--rsync-args 'gopher "/tmp/gopher/" t)))
      (should (member "--delete" gemini))
      (should (member "--dry-run" gemini))
      (should-not (member "--delete" gopher))
      (should (member "--dry-run" gopher))
      (should (member "--safe-links" gopher))
      (should (member "--no-perms" gopher))
      (should (member "--checksum" gopher)))))

(provide 'kaun-tests)
;;; kaun-tests.el ends here
