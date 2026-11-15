;;; orglife-digest-tests.el --- Tests for config-org-digest -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'org)
(require 'org-id)
(require 'parse-time)
(require 'iso8601)

(defconst orglife-digest-test-repo-root
  (expand-file-name "../.." (file-name-directory (or load-file-name buffer-file-name))))

;; Doom macros are not present in batch Emacs.
(unless (fboundp 'after!)
  (defmacro after! (_feature &rest body) `(progn ,@body)))
(unless (fboundp 'map!)
  (defmacro map! (&rest _args) nil))

(load-file (expand-file-name "users/doom.d/config-org-digest.el"
                             orglife-digest-test-repo-root))

;;;; Fixtures

(defun orglife-digest-test--now ()
  "A fixed Wednesday: 2026-09-16 10:00 UTC."
  (parse-iso8601-time-string "2026-09-16T10:00:00Z"))

(defun orglife-digest-test--monday ()
  "A fixed Monday: 2026-09-14 10:00 UTC."
  (parse-iso8601-time-string "2026-09-14T10:00:00Z"))

(defun orglife-digest-test--item (type key hours-ago &rest extra)
  "Build an item of TYPE with KEY last updated HOURS-AGO."
  (append (list :type type
                :key key
                :title (format "%s title" key)
                :state "open"
                :url (format "https://example.invalid/%s" key)
                :updated (- (float-time (orglife-digest-test--now))
                            (* hours-ago 3600)))
          extra))

(defmacro orglife-digest-test--with-temp-roam (&rest body)
  "Run BODY with the digest directories pointed at a temp tree."
  `(let* ((root (make-temp-file "orglife-digest-" t))
          (org-life-digest-roam-directory root)
          (org-life-digest-directory (expand-file-name "digests/" root))
          (org-life-digest-entities-directory (expand-file-name "entities/" root)))
     (unwind-protect (progn ,@body)
       (delete-directory root t))))

;;;; Window and classification

(ert-deftest orglife-digest-window-is-24h-on-weekdays ()
  (should (= (org-life-digest--window-seconds (orglife-digest-test--now))
             (* 24 60 60))))

(ert-deftest orglife-digest-window-widens-to-72h-on-monday ()
  (should (= (org-life-digest--window-seconds (orglife-digest-test--monday))
             (* 72 60 60))))

(ert-deftest orglife-digest-classify-splits-now-from-overall ()
  (let* ((fresh (orglife-digest-test--item 'pr "1" 2))
         (old (orglife-digest-test--item 'pr "2" 100))
         (model (org-life-digest--classify (list fresh old)
                                           (orglife-digest-test--now))))
    (should (equal '("1") (mapcar (lambda (i) (plist-get i :key))
                                  (plist-get model :now))))
    (should (equal '("2") (mapcar (lambda (i) (plist-get i :key))
                                  (plist-get model :overall))))))

(ert-deftest orglife-digest-classify-boundary-is-inclusive-at-window-edge ()
  (let* ((edge (orglife-digest-test--item 'pr "edge" 24))
         (model (org-life-digest--classify (list edge) (orglife-digest-test--now))))
    ;; Exactly 24h old sits on the cutoff and counts as Now, not background.
    (should (equal '("edge") (mapcar (lambda (i) (plist-get i :key))
                                     (plist-get model :now))))))

(ert-deftest orglife-digest-classify-monday-pulls-in-the-weekend ()
  (let* ((friday (list :type 'pr :key "fri" :title "t" :state "open"
                       :updated (- (float-time (orglife-digest-test--monday))
                                   (* 60 3600))))
         (model (org-life-digest--classify (list friday)
                                           (orglife-digest-test--monday))))
    ;; 60h back is outside a 24h window but inside Monday's 72h window.
    (should (equal '("fri") (mapcar (lambda (i) (plist-get i :key))
                                    (plist-get model :now))))))

(ert-deftest orglife-digest-classify-marks-stale-per-type ()
  (let* ((pr (orglife-digest-test--item 'pr "old-pr" (* 5 24)))
         (ticket (orglife-digest-test--item 'jira "CT-1" (* 5 24)))
         (model (org-life-digest--classify (list pr ticket)
                                           (orglife-digest-test--now)))
         (stale (mapcar (lambda (i) (plist-get i :key)) (plist-get model :stale))))
    ;; 5 days: past the 3-day PR limit, inside the 14-day ticket limit.
    (should (member "old-pr" stale))
    (should-not (member "CT-1" stale))))

(ert-deftest orglife-digest-classify-treats-missing-timestamp-as-ancient ()
  (let* ((item (list :type 'pr :key "no-date" :title "t" :state "open"))
         (model (org-life-digest--classify (list item) (orglife-digest-test--now))))
    (should (plist-get model :overall))
    (should (plist-get model :stale))))

;;;; Slugs

(ert-deftest orglife-digest-slug-is-deterministic ()
  (let ((item (orglife-digest-test--item 'pr "28137" 1)))
    (should (equal (org-life-digest--slug item) (org-life-digest--slug item)))
    (should (equal "pr-komodo-28137" (org-life-digest--slug item)))))

(ert-deftest orglife-digest-slug-downcases-jira-keys ()
  (should (equal "jira-build-48"
                 (org-life-digest--slug (orglife-digest-test--item 'jira "BUILD-48" 1)))))

;;;; Entity nodes

(ert-deftest orglife-digest-entity-node-is-find-or-create ()
  (orglife-digest-test--with-temp-roam
   (let* ((item (orglife-digest-test--item 'jira "BUILD-48" 1))
          (now (orglife-digest-test--now))
          (first-id (org-life-digest--ensure-entity item now))
          (second-id (org-life-digest--ensure-entity item now)))
     (should (stringp first-id))
     ;; Re-running must reuse the id, or accumulated backlinks break.
     (should (equal first-id second-id))
     (should (= 1 (length (directory-files org-life-digest-entities-directory
                                           nil "\\.org\\'")))))))

(ert-deftest orglife-digest-entity-node-refreshes-status-and-last-seen ()
  (orglife-digest-test--with-temp-roam
   (let* ((item (orglife-digest-test--item 'jira "BUILD-48" 1))
          (now (orglife-digest-test--now))
          (id (org-life-digest--ensure-entity item now)))
     (org-life-digest--ensure-entity
      (plist-put (copy-sequence item) :state "Done") now)
     (with-temp-buffer
       (insert-file-contents (org-life-digest--entity-file item))
       (should (equal id (org-life-digest--read-property "ID")))
       (should (equal "Done" (org-life-digest--read-property "STATUS")))
       (should (equal (format-time-string "%Y-%m-%d" now)
                      (org-life-digest--read-property "LAST_SEEN")))))))

(ert-deftest orglife-digest-entity-node-tags-prs-and-tickets-differently ()
  (orglife-digest-test--with-temp-roam
   (let ((now (orglife-digest-test--now)))
     (org-life-digest--ensure-entity (orglife-digest-test--item 'pr "1" 1) now)
     (org-life-digest--ensure-entity (orglife-digest-test--item 'jira "CT-1" 1) now)
     (let ((files (directory-files org-life-digest-entities-directory t "\\.org\\'")))
       (should (= 2 (length files)))
       (should (cl-some (lambda (f)
                          (with-temp-buffer (insert-file-contents f)
                                            (string-match-p ":pr:" (buffer-string))))
                        files))
       (should (cl-some (lambda (f)
                          (with-temp-buffer (insert-file-contents f)
                                            (string-match-p ":jira:" (buffer-string))))
                        files))))))

;;;; Rendering

(ert-deftest orglife-digest-render-separates-now-from-overall ()
  (orglife-digest-test--with-temp-roam
   (let* ((now (orglife-digest-test--now))
          (model (org-life-digest--classify
                  (list (orglife-digest-test--item 'pr "1" 2)
                        (orglife-digest-test--item 'pr "2" 200))
                  now))
          (text (org-life-digest--render model now)))
     (should (string-match-p "^\\* Now" text))
     (should (string-match-p "^\\* Overall" text))
     ;; Now must come before Overall so what is happening reads first.
     (should (< (string-match "\\* Now" text) (string-match "\\* Overall" text))))))

(ert-deftest orglife-digest-render-links-by-id ()
  (orglife-digest-test--with-temp-roam
   (let* ((now (orglife-digest-test--now))
          (model (org-life-digest--classify
                  (list (orglife-digest-test--item 'pr "28137" 1)) now))
          (text (org-life-digest--render model now)))
     (should (string-match-p "\\[\\[id:[^]]+\\]\\[#28137\\]\\]" text)))))

(ert-deftest orglife-digest-render-groups-pod-members-by-name ()
  (orglife-digest-test--with-temp-roam
   (let* ((now (orglife-digest-test--now))
          (item (orglife-digest-test--item 'pr "9" 1 :author "jheuton14"))
          (model (org-life-digest--classify (list item) now))
          (text (org-life-digest--render model now)))
     (should (string-match-p "Jeff Heuton" text)))))

(ert-deftest orglife-digest-render-surfaces-warnings ()
  (orglife-digest-test--with-temp-roam
   (let* ((now (orglife-digest-test--now))
          (model (org-life-digest--classify nil now))
          (text (org-life-digest--render model now '("GitHub unavailable: boom"))))
     (should (string-match-p "^\\* WARNING GitHub unavailable" text)))))

;;;; Correlation — PR <-> Jira ticket

(ert-deftest orglife-digest-extracts-ticket-keys-from-pr-title ()
  (should (equal '("BUILD-48")
                 (org-life-digest--ticket-keys-in
                  "feat(datadog): [BUILD-48] Updated Datadog SDK")))
  (should (equal '("BUILD-39")
                 (org-life-digest--ticket-keys-in
                  "fix(mcp): BUILD-39 name the operation in tool error messages"))))

(ert-deftest orglife-digest-extracts-ticket-keys-from-branch ()
  (should (equal '("BUILD-48")
                 (org-life-digest--pr-ticket-keys
                  (list :title "feat: datadog" :branch "jon/BUILD-48-update-datadog")))))

(ert-deftest orglife-digest-ticket-keys-are-deduped-and-upcased ()
  (should (equal '("CORE-208")
                 (org-life-digest--ticket-keys-in "core-208 and CORE-208 again"))))

(ert-deftest orglife-digest-ignores-keys-from-unknown-projects ()
  (should (null (org-life-digest--ticket-keys-in "ACME-1 XYZ-99 fixes things"))))

(ert-deftest orglife-digest-correlate-links-pr-to-ticket-both-ways ()
  (let* ((pr (list :type 'pr :key "28137"
                   :title "feat(datadog): [BUILD-48] Updated Datadog SDK"))
         (tk (list :type 'jira :key "BUILD-48" :title "Update DataDog frontend SDK"))
         (result (org-life-digest--correlate (list pr) (list tk)))
         (pr* (car (nth 0 result)))
         (tk* (car (nth 1 result))))
    (should (equal '("BUILD-48")
                   (mapcar (lambda (t) (plist-get t :key)) (plist-get pr* :tickets))))
    (should (equal '("28137")
                   (mapcar (lambda (p) (plist-get p :key)) (plist-get tk* :prs))))))

(ert-deftest orglife-digest-correlate-keeps-unmatched-keys-visible ()
  (let* ((pr (list :type 'pr :key "1" :title "fix: BUILD-999 something"))
         (result (org-life-digest--correlate (list pr) nil))
         (pr* (car (nth 0 result))))
    ;; No active ticket matched, but the reference must not vanish.
    (should (null (plist-get pr* :tickets)))
    (should (equal '("BUILD-999") (plist-get pr* :ticket-keys)))))

(ert-deftest orglife-digest-renders-ticket-nested-under-its-pr ()
  (orglife-digest-test--with-temp-roam
   (let* ((now (orglife-digest-test--now))
          (pr (plist-put (copy-sequence (orglife-digest-test--item 'pr "28137" 1))
                         :title "feat(datadog): [BUILD-48] Datadog SDK"))
          (tk (plist-put
               (plist-put (copy-sequence (orglife-digest-test--item 'jira "BUILD-48" 1))
                          :title "Update DataDog frontend SDK")
               :state "In Progress"))
          (result (org-life-digest--correlate (list pr) (list tk)))
          (lines (org-life-digest--lines-for (car (nth 0 result)) now)))
     (should (= 2 (length lines)))
     (should (string-match-p "#28137" (nth 0 lines)))
     ;; The ticket is indented beneath the PR, carrying its own status.
     (should (string-prefix-p "  - " (nth 1 lines)))
     (should (string-match-p "BUILD-48" (nth 1 lines)))
     (should (string-match-p "In Progress" (nth 1 lines))))))

(ert-deftest orglife-digest-renders-unmatched-key-as-plain-jira-link ()
  (orglife-digest-test--with-temp-roam
   (let* ((now (orglife-digest-test--now))
          (pr (plist-put (copy-sequence (orglife-digest-test--item 'pr "1" 1))
                         :title "fix: BUILD-999 thing"))
          (result (org-life-digest--correlate (list pr) nil))
          (lines (org-life-digest--lines-for (car (nth 0 result)) now)))
     (should (cl-some (lambda (l) (string-match-p "BUILD-999.*not in active work" l))
                      lines)))))

;;;; Detail line

(ert-deftest orglife-digest-detail-includes-review-and-ci ()
  (let ((line (org-life-digest--detail
               (list :state "open" :review "approved" :ci "CI green"
                     :author "JonnyWalker81"))))
    (should (string-match-p "open" line))
    (should (string-match-p "approved" line))
    (should (string-match-p "CI green" line))
    (should (string-match-p "JonnyWalker81" line))))

(ert-deftest orglife-digest-review-and-ci-labels-map-gh-values ()
  (should (equal "approved" (org-life-digest--review-label "APPROVED")))
  (should (equal "changes requested" (org-life-digest--review-label "CHANGES_REQUESTED")))
  (should (null (org-life-digest--review-label nil)))
  (should (equal "CI failing"
                 (org-life-digest--ci-label '(((conclusion . "FAILURE"))))))
  (should (equal "CI green"
                 (org-life-digest--ci-label '(((conclusion . "SUCCESS"))))))
  (should (null (org-life-digest--ci-label nil))))

;;;; Jira fetcher guard

(ert-deftest orglife-digest-fetch-jira-requires-org-jira ()
  ;; Doom loads org-jira lazily; without the require the whole Jira half
  ;; degrades to a WARNING. Assert the require is present in the source.
  (let ((src (with-temp-buffer
               (insert-file-contents
                (expand-file-name "users/doom.d/config-org-digest.el"
                                  orglife-digest-test-repo-root))
               (buffer-string))))
    (should (string-match-p "(require 'org-jira nil t)" src))))

;;;; Wiring

(ert-deftest orglife-digest-is-loaded-from-config-el ()
  (let ((content (with-temp-buffer
                   (insert-file-contents
                    (expand-file-name "users/doom.d/config.el"
                                      orglife-digest-test-repo-root))
                   (buffer-string))))
    (should (string-match-p "(load! \"config-org-digest\")" content))))

(ert-deftest orglife-digest-systemd-units-are-darwin-guarded ()
  (let ((content (with-temp-buffer
                   (insert-file-contents
                    (expand-file-name "users/common/services.nix"
                                      orglife-digest-test-repo-root))
                   (buffer-string))))
    (should (string-match-p "systemd.user.services.org-digest" content))
    (should (string-match-p "systemd.user.timers.org-digest" content))
    ;; services.nix is shared with the darwin configs, where user timers do not exist.
    (should (string-match-p
             "systemd.user.services.org-digest = lib.mkIf (!pkgs.stdenv.hostPlatform.isDarwin)"
             content))
    (should (string-match-p
             "systemd.user.timers.org-digest = lib.mkIf (!pkgs.stdenv.hostPlatform.isDarwin)"
             content))
    ;; editors.nix picks emacs-unstable on darwin; a hardcoded pkgs.emacs would
    ;; point the timer at a different Emacs than the one installed.
    (should (string-match-p "programs.emacs.finalPackage" content))))

;;; orglife-digest-tests.el ends here
