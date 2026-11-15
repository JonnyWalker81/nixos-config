;;; config-org-digest.el --- Daily Jira + PR digest as org-roam nodes -*- lexical-binding: t; -*-
;;
;; Mirrors the cloud "Daily Jira + PR Digest" routine into ~/org/roam as org-roam
;; nodes, so digests interlink with per-ticket and per-PR entity nodes and
;; backlinks accumulate over time.
;;
;; Runs INSIDE Emacs on purpose: `jiralib' is already authenticated via
;; config-org-jira.el (token in ~/.authinfo) and `gh' is authenticated locally,
;; so this needs no new credentials.
;;
;; Entry points:
;;   M-x org-life-digest-refresh   regenerate today's digest node
;;   (org-life-digest-generate)    same, callable from a systemd timer via emacsclient
;;
;; Design notes: docs/superpowers/specs/2026-09-14-org-digest-knowledge-base-design.md

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'org)
(require 'org-id)
(require 'parse-time)
(require 'iso8601)

;;;; Configuration

(defvar org-life-digest-roam-directory
  (file-truename (expand-file-name "~/org/roam/"))
  "Root org-roam directory; digests and entities live beneath it.")

(defvar org-life-digest-directory
  (expand-file-name "digests/" org-life-digest-roam-directory)
  "Directory holding one digest node per day.")

(defvar org-life-digest-entities-directory
  (expand-file-name "entities/" org-life-digest-roam-directory)
  "Directory holding one node per PR and per Jira issue.")

(defvar org-life-digest-repo "JoinCAD/komodo"
  "GitHub repository the digest covers.")

(defvar org-life-digest-jira-projects
  '("BUILD" "CORE" "CT" "DATA" "OPP" "PROJ")
  "Jira project keys the digest covers.")

(defvar org-life-digest-pr-stale-days 3
  "Open PRs untouched this many days are reported as stale.")

(defvar org-life-digest-ticket-stale-days 14
  "Active tickets untouched this many days are reported as stale.")

(defvar org-life-digest-self
  '(:github "JonnyWalker81" :jira "Jonathan Rothberg")
  "Identity of the digest's owner.")

(defvar org-life-digest-pod
  '((:name "Jeff Heuton"       :github "jheuton14"        :jira "jeffrey")
    (:name "Pavel Burmistrov"  :github "pavelbrm"         :jira "Pavel Brm")
    (:name "Kristina Kosina"   :github "kristinauko"      :jira "Kristina Kosina")
    (:name "Augusto Roman"     :github "misterpickypants" :jira "Augusto Roman")
    (:name "Kevin Rakestraw"   :github "ktrakestraw"      :jira "Kevin Rakestraw")
    (:name "Tim Ngo"           :github "tmngo"            :jira "Tim Ngo"))
  "Jon's six direct reports. GitHub login and Jira displayName differ for several.")

;;;; Time helpers

(defun org-life-digest--iso->seconds (iso)
  "Convert ISO-8601 string ISO to float seconds since the epoch.
Returns nil when ISO is nil or unparseable."
  (when (and iso (stringp iso) (not (string-empty-p iso)))
    (ignore-errors (float-time (parse-iso8601-time-string iso)))))

(defun org-life-digest--window-seconds (&optional now)
  "Length of the activity window ending at NOW, in seconds.
24 hours normally, 72 hours on Mondays so the weekend is covered."
  (let ((dow (string-to-number (format-time-string "%u" (or now (current-time))))))
    (if (= dow 1) (* 72 60 60) (* 24 60 60))))

(defun org-life-digest--age-days (item now)
  "Days since ITEM was last updated, relative to NOW."
  (let ((updated (plist-get item :updated)))
    (if updated
        (/ (- (float-time now) updated) 86400.0)
      most-positive-fixnum)))

;;;; Identity

(defun org-life-digest--person (item)
  "Return the pod member plist ITEM belongs to, or nil."
  (let ((gh (plist-get item :author))
        (jira (plist-get item :assignee)))
    (cl-find-if (lambda (p)
                  (or (and gh (string= gh (plist-get p :github)))
                      (and jira (string= jira (plist-get p :jira)))))
                org-life-digest-pod)))

(defun org-life-digest--mine-p (item)
  "Non-nil when ITEM belongs to the digest owner."
  (let ((gh (plist-get item :author))
        (jira (plist-get item :assignee)))
    (or (and gh (string= gh (plist-get org-life-digest-self :github)))
        (and jira (string= jira (plist-get org-life-digest-self :jira))))))

;;;; Classification

(defun org-life-digest--stale-p (item now)
  "Non-nil when ITEM has gone stale as of NOW."
  (let ((limit (if (eq (plist-get item :type) 'pr)
                   org-life-digest-pr-stale-days
                 org-life-digest-ticket-stale-days)))
    (> (org-life-digest--age-days item now) limit)))

(defun org-life-digest--classify (items &optional now)
  "Split ITEMS into :now, :overall and :stale buckets relative to NOW.

:now      changed inside the activity window
:overall  still open but untouched in the window
:stale    a subset of :overall past the per-type staleness limit

Items carry :updated as float seconds; a nil :updated sorts as ancient."
  (let* ((now (or now (current-time)))
         (cutoff (- (float-time now) (org-life-digest--window-seconds now)))
         now-items overall stale)
    (dolist (item items)
      (let ((updated (plist-get item :updated)))
        (if (and updated (>= updated cutoff))
            (push item now-items)
          (push item overall)
          (when (org-life-digest--stale-p item now)
            (push item stale)))))
    (list :now (org-life-digest--sort (nreverse now-items))
          :overall (org-life-digest--sort (nreverse overall))
          :stale (org-life-digest--sort (nreverse stale)))))

(defun org-life-digest--sort (items)
  "Sort ITEMS most recently updated first."
  (sort (copy-sequence items)
        (lambda (a b) (> (or (plist-get a :updated) 0)
                         (or (plist-get b :updated) 0)))))

;;;; Entity nodes

(defun org-life-digest--slug (item)
  "Deterministic slug for ITEM's entity node.

Deliberately NOT the timestamp+slug convention used for hand-authored roam
notes: the generator must find-or-create these every run, so the name has to be
derivable from the key alone.  See the design doc."
  (pcase (plist-get item :type)
    ('pr (format "pr-%s-%s"
                 (car (last (split-string org-life-digest-repo "/")))
                 (plist-get item :key)))
    (_ (format "jira-%s" (downcase (plist-get item :key))))))

(defun org-life-digest--entity-file (item)
  "Absolute path of ITEM's entity node."
  (expand-file-name (concat (org-life-digest--slug item) ".org")
                    org-life-digest-entities-directory))

(defun org-life-digest--entity-title (item)
  "Human title for ITEM's entity node."
  (pcase (plist-get item :type)
    ('pr (format "PR #%s %s" (plist-get item :key) (plist-get item :title)))
    (_ (format "%s %s" (plist-get item :key) (plist-get item :title)))))

(defun org-life-digest--read-property (key)
  "Return the value of property KEY in the current buffer, or nil."
  (save-excursion
    (goto-char (point-min))
    (when (re-search-forward (format "^:%s:[ \t]+\\(.*\\)$" (regexp-quote key)) nil t)
      (string-trim (match-string 1)))))

(defun org-life-digest--set-property (key value)
  "Set property KEY to VALUE in the current buffer, inserting if absent."
  (save-excursion
    (goto-char (point-min))
    (if (re-search-forward (format "^:%s:[ \t]+.*$" (regexp-quote key)) nil t)
        (replace-match (format ":%s: %s" key value) t t)
      (when (re-search-forward "^:END:$" nil t)
        (beginning-of-line)
        (insert (format ":%s: %s\n" key value))))))

(defun org-life-digest--ensure-entity (item now)
  "Find or create ITEM's entity node, returning its org id.

Existing nodes keep their :ID: so accumulated backlinks survive; only :STATUS:
and :LAST_SEEN: are refreshed."
  (make-directory org-life-digest-entities-directory t)
  (let* ((file (org-life-digest--entity-file item))
         (seen (format-time-string "%Y-%m-%d" now)))
    (if (file-exists-p file)
        (with-temp-buffer
          (insert-file-contents file)
          (let ((id (org-life-digest--read-property "ID")))
            (org-life-digest--set-property "STATUS" (or (plist-get item :state) ""))
            (org-life-digest--set-property "LAST_SEEN" seen)
            (write-region (point-min) (point-max) file nil 'quiet)
            id))
      (let ((id (org-id-new)))
        (with-temp-buffer
          (insert ":PROPERTIES:\n")
          (insert (format ":ID:        %s\n" id))
          (insert (format ":CUSTOM_ID: %s\n" (plist-get item :key)))
          (insert (format ":STATUS:    %s\n" (or (plist-get item :state) "")))
          (insert (format ":ASSIGNEE:  %s\n"
                          (or (plist-get item :assignee) (plist-get item :author) "")))
          (insert (format ":URL:       %s\n" (or (plist-get item :url) "")))
          (insert (format ":LAST_SEEN: %s\n" seen))
          (insert ":END:\n")
          (insert (format "#+title: %s\n" (org-life-digest--entity-title item)))
          (insert (format "#+filetags: :%s:\n"
                          (if (eq (plist-get item :type) 'pr) "pr" "jira")))
          (write-region (point-min) (point-max) file nil 'quiet))
        id))))

;;;; Correlation

(defun org-life-digest--ticket-key-regexp ()
  "Regexp matching any Jira key in `org-life-digest-jira-projects'."
  (format "\\b\\(%s\\)-[0-9]+\\b"
          (string-join org-life-digest-jira-projects "\\|")))

(defun org-life-digest--ticket-keys-in (text)
  "Jira keys mentioned in TEXT, upcased and de-duplicated, in order.

komodo PR titles and branches carry the key inline, e.g.
\"feat(datadog): [BUILD-48] Updated Datadog SDK\" or \"jon/BUILD-48-datadog\"."
  (when (and text (stringp text))
    (let ((case-fold-search t)
          (re (org-life-digest--ticket-key-regexp))
          (start 0) keys)
      (while (string-match re text start)
        (cl-pushnew (upcase (match-string 0 text)) keys :test #'equal)
        (setq start (match-end 0)))
      (nreverse keys))))

(defun org-life-digest--pr-ticket-keys (pr)
  "Jira keys referenced by PR, from its title and head branch."
  (delete-dups
   (append (org-life-digest--ticket-keys-in (plist-get pr :title))
           (org-life-digest--ticket-keys-in (plist-get pr :branch)))))

(defun org-life-digest--correlate (prs tickets)
  "Cross-link PRS and TICKETS, returning (PRS TICKETS) with links attached.

Each PR gains :tickets, a list of the ticket plists it references.  Each ticket
gains :prs, the PR plists that reference it.  The join key is the Jira issue key
as it appears in the PR title or branch name."
  (let ((by-key (make-hash-table :test #'equal))
        (linked (make-hash-table :test #'equal)))
    (dolist (tk tickets)
      (puthash (upcase (plist-get tk :key)) tk by-key))
    (let ((prs* (mapcar
                 (lambda (pr)
                   (let* ((keys (org-life-digest--pr-ticket-keys pr))
                          (hits (delq nil (mapcar (lambda (k) (gethash k by-key)) keys))))
                     (dolist (tk hits)
                       (puthash (upcase (plist-get tk :key))
                                (cons pr (gethash (upcase (plist-get tk :key)) linked))
                                linked))
                     ;; Keep unresolved keys visible: a referenced ticket may sit
                     ;; outside the active-work query and still be worth naming.
                     (append pr (list :tickets hits :ticket-keys keys))))
                 prs)))
      (list prs*
            (mapcar (lambda (tk)
                      (append tk (list :prs (reverse (gethash (upcase (plist-get tk :key))
                                                              linked)))))
                    tickets)))))

;;;; Rendering

(defun org-life-digest--detail (item)
  "Trailing detail for ITEM: state, review, CI, owner."
  (let* ((bits (delq nil
                     (list (plist-get item :state)
                           (plist-get item :review)
                           (plist-get item :ci)
                           (plist-get item :issuetype)
                           (or (plist-get item :assignee) (plist-get item :author))))))
    (if bits (concat " — " (string-join bits " · ")) "")))

(defun org-life-digest--link (item now &optional indent)
  "Org list line for ITEM, linking to its entity node.
INDENT is a prefix string for nesting."
  (let ((id (org-life-digest--ensure-entity item now)))
    (format "%s- [[id:%s][%s]] %s%s"
            (or indent "")
            id
            (if (eq (plist-get item :type) 'pr)
                (format "#%s" (plist-get item :key))
              (plist-get item :key))
            (plist-get item :title)
            (org-life-digest--detail item))))

(defun org-life-digest--lines-for (item now)
  "ITEM's line plus, for a PR, one nested line per Jira ticket it references.

This is the PR<->ticket relationship made visible: the ticket that a PR
implements is shown under it with its own status and owner, rather than being
left as a bare key inside the PR title."
  (let ((lines (list (org-life-digest--link item now))))
    (when (eq (plist-get item :type) 'pr)
      (dolist (tk (plist-get item :tickets))
        (push (org-life-digest--link tk now "  ") lines))
      ;; Keys named in the title that no active ticket matched.
      (dolist (k (cl-set-difference
                  (plist-get item :ticket-keys)
                  (mapcar (lambda (tk) (upcase (plist-get tk :key)))
                          (plist-get item :tickets))
                  :test #'equal))
        (push (format "  - [[https://join-build.atlassian.net/browse/%s][%s]] — not in active work" k k)
              lines)))
    (nreverse lines)))

(defun org-life-digest--group-lines (items now)
  "Render the PRs in ITEMS grouped by pod member, then everyone else.

Tickets are intentionally excluded: a ticket linked to a PR already renders
nested under it, and an unlinked ticket renders in its own section.  Including
them here listed each one twice."
  (let ((items (cl-remove-if-not (lambda (i) (eq (plist-get i :type) 'pr)) items))
        (out '()))
    (dolist (person org-life-digest-pod)
      (let ((theirs (cl-remove-if-not
                     (lambda (i) (eq person (org-life-digest--person i)))
                     items)))
        (when theirs
          (push (format "*** %s" (plist-get person :name)) out)
          (dolist (i theirs)
            (dolist (l (org-life-digest--lines-for i now)) (push l out))))))
    (let ((others (cl-remove-if (lambda (i)
                                  (or (org-life-digest--person i)
                                      (org-life-digest--mine-p i)))
                                items)))
      (when others
        (push "*** Other engineers" out)
        (dolist (i others)
          (dolist (l (org-life-digest--lines-for i now)) (push l out)))))
    (nreverse out)))

(defun org-life-digest--render (model now &optional warnings)
  "Render MODEL (a classify result) as the body of a digest node for NOW.
WARNINGS is a list of strings describing sources that failed."
  (let* ((now-items (plist-get model :now))
         (overall (plist-get model :overall))
         (stale (plist-get model :stale))
         (mine (cl-remove-if-not #'org-life-digest--mine-p now-items))
         (rest (cl-remove-if #'org-life-digest--mine-p now-items))
         (lines '()))
    (push "* Now" lines)
    (when mine
      (push "** Yours" lines)
      (dolist (i mine)
        (dolist (l (org-life-digest--lines-for i now)) (push l lines))))
    (when rest
      (push "** My pod" lines)
      (setq lines (append (nreverse (org-life-digest--group-lines rest now)) lines)))
    (let ((orphans (cl-remove-if-not
                    (lambda (i) (and (eq (plist-get i :type) 'jira)
                                     (null (plist-get i :prs))))
                    now-items)))
      (when orphans
        (push "** Tickets with no PR" lines)
        (dolist (i orphans) (push (org-life-digest--link i now) lines))))
    (unless now-items
      (push "Nothing moved in this window." lines))
    (push "* Overall" lines)
    (push (format "%d open item%s untouched in this window."
                  (length overall) (if (= 1 (length overall)) "" "s"))
          lines)
    (dolist (i (seq-take overall 10)) (push (org-life-digest--link i now) lines))
    (when stale
      (push "* Stale" lines)
      (push (format "%d item%s past the staleness limit."
                    (length stale) (if (= 1 (length stale)) "" "s"))
            lines)
      (dolist (i (seq-take stale 10)) (push (org-life-digest--link i now) lines)))
    (dolist (w warnings)
      (push (format "* WARNING %s" w) lines))
    (string-join (nreverse lines) "\n")))

;;;; Fetchers

(defun org-life-digest--review-label (decision)
  "Human label for a gh reviewDecision DECISION.
gh omits the field entirely when no review has happened, and json-parse can
yield :null, so both must read as \"no review state\" rather than a label."
  (cond
   ((or (null decision) (eq decision :null) (equal decision "")) nil)
   ((equal decision "APPROVED") "approved")
   ((equal decision "CHANGES_REQUESTED") "changes requested")
   ((equal decision "REVIEW_REQUIRED") "needs review")
   (t (downcase (format "%s" decision)))))

(defun org-life-digest--ci-label (rollup)
  "Human label for a gh statusCheckRollup ROLLUP."
  (let ((entries (append rollup nil)))
    (cond
     ((null entries) nil)
     ((cl-some (lambda (e) (member (alist-get 'conclusion e) '("FAILURE" "TIMED_OUT")))
               entries)
      "CI failing")
     ((cl-some (lambda (e) (member (alist-get 'status e) '("IN_PROGRESS" "QUEUED" "PENDING")))
               entries)
      "CI running")
     (t "CI green"))))


(defun org-life-digest--fetch-prs ()
  "Open PRs for `org-life-digest-repo' via the gh CLI.
Signals an error when gh is missing or fails."
  (unless (executable-find "gh")
    (error "gh CLI not found on PATH"))
  (with-temp-buffer
    (let ((status (call-process
                   "gh" nil t nil
                   "pr" "list" "--repo" org-life-digest-repo
                   "--state" "open" "--limit" "200"
                   ;; statusCheckRollup is deliberately NOT here: asking for it
                   ;; across 200 PRs makes GitHub's GraphQL endpoint time out
                   ;; (HTTP 504). CI is fetched per-PR for Now items only.
                   "--json" (concat "number,title,author,updatedAt,isDraft,url,"
                                    "headRefName,reviewDecision"))))
      (unless (zerop status)
        (error "gh pr list failed (exit %s): %s" status (buffer-string)))
      (goto-char (point-min))
      (mapcar (lambda (pr)
                (list :type 'pr
                      :key (number-to-string (alist-get 'number pr))
                      :title (alist-get 'title pr)
                      :author (alist-get 'login (alist-get 'author pr))
                      :state (if (eq t (alist-get 'isDraft pr)) "draft" "open")
                      :branch (alist-get 'headRefName pr)
                      :review (org-life-digest--review-label (alist-get 'reviewDecision pr))
                      :url (alist-get 'url pr)
                      :updated (org-life-digest--iso->seconds
                                (alist-get 'updatedAt pr))))
              (append (json-parse-buffer :object-type 'alist :array-type 'list) nil)))))

(defun org-life-digest--fetch-jira ()
  "Active Jira issues across `org-life-digest-jira-projects' via jiralib.

Doom loads org-jira lazily, so `jiralib-do-jql-search' is NOT bound until
org-jira is required -- without this the whole Jira half silently degrades to a
WARNING heading.  Requiring it here is load-bearing."
  (require 'org-jira nil t)
  (unless (fboundp 'jiralib-do-jql-search)
    (error "jiralib unavailable even after requiring org-jira"))
  (let ((jql (format "project in (%s) AND status in (\"In Progress\",\"In Review\") ORDER BY updated DESC"
                     (string-join org-life-digest-jira-projects ","))))
    (mapcar (lambda (issue)
              (let ((fields (alist-get 'fields issue)))
                (list :type 'jira
                      :key (alist-get 'key issue)
                      :title (alist-get 'summary fields)
                      :assignee (alist-get 'displayName (alist-get 'assignee fields))
                      :state (alist-get 'name (alist-get 'status fields))
                      :issuetype (alist-get 'name (alist-get 'issuetype fields))
                      :url (format "https://join-build.atlassian.net/browse/%s"
                                   (alist-get 'key issue))
                      :updated (org-life-digest--iso->seconds
                                (alist-get 'updated fields)))))
            (append (funcall 'jiralib-do-jql-search jql 200) nil))))

(defun org-life-digest--enrich-ci (prs)
  "Attach :ci to each PR in PRS by querying it individually.

Only ever called for the handful of PRs in the Now section -- the bulk list
query cannot carry statusCheckRollup without timing out."
  (mapcar
   (lambda (pr)
     (if (not (eq (plist-get pr :type) 'pr))
         pr
       (let ((ci (ignore-errors
                   (with-temp-buffer
                     (when (zerop (call-process
                                   "gh" nil t nil
                                   "pr" "view" (plist-get pr :key)
                                   "--repo" org-life-digest-repo
                                   "--json" "statusCheckRollup"))
                       (goto-char (point-min))
                       (org-life-digest--ci-label
                        (alist-get 'statusCheckRollup
                                   (json-parse-buffer :object-type 'alist
                                                      :array-type 'list))))))))
         (if ci (append pr (list :ci ci)) pr))))
   prs))

;;;; Entry points

(defun org-life-digest--file (now)
  "Path of the digest node for NOW."
  (expand-file-name (format "%s-digest-%s.org"
                            (format-time-string "%Y%m%dT%H%M%S" now)
                            (format-time-string "%Y-%m-%d" now))
                    org-life-digest-directory))

(defun org-life-digest--existing-file (now)
  "Existing digest file for NOW's date, if one was already written."
  (car (file-expand-wildcards
        (expand-file-name (format "*-digest-%s.org"
                                  (format-time-string "%Y-%m-%d" now))
                          org-life-digest-directory))))

;;;###autoload
(defun org-life-digest-generate (&optional now)
  "Generate the digest node for NOW (defaults to the current time).

Re-running for a date rewrites the body but preserves the node's :ID:, so
backlinks already pointing at that digest survive.  Returns the file path."
  (let* ((now (or now (current-time)))
         (warnings '())
         (prs (condition-case err (org-life-digest--fetch-prs)
                (error (push (format "GitHub unavailable: %s"
                                     (error-message-string err))
                             warnings)
                       nil)))
         (tickets (condition-case err (org-life-digest--fetch-jira)
                    (error (push (format "Jira unavailable: %s"
                                         (error-message-string err))
                                 warnings)
                           nil))))
    (when (= 2 (length warnings))
      (error "Both GitHub and Jira failed; refusing to write a digest: %s"
             (string-join warnings "; ")))
    (make-directory org-life-digest-directory t)
    (let* ((correlated (org-life-digest--correlate prs tickets))
           (model0 (org-life-digest--classify
                    (append (nth 0 correlated) (nth 1 correlated)) now))
           (model (plist-put (copy-sequence model0)
                             :now (org-life-digest--enrich-ci
                                   (plist-get model0 :now))))
           (existing (org-life-digest--existing-file now))
           (file (or existing (org-life-digest--file now)))
           (id (if existing
                   (with-temp-buffer
                     (insert-file-contents file)
                     (org-life-digest--read-property "ID"))
                 (org-id-new)))
           (body (org-life-digest--render model now (nreverse warnings))))
      (with-temp-buffer
        (insert ":PROPERTIES:\n")
        (insert (format ":ID:       %s\n" id))
        (insert ":END:\n")
        (insert (format "#+title: Digest %s\n" (format-time-string "%Y-%m-%d" now)))
        (insert (format "#+date: %s\n" (format-time-string "[%Y-%m-%d %a %H:%M]" now)))
        (insert "#+filetags: :digest:\n\n")
        (insert body)
        (insert "\n")
        (write-region (point-min) (point-max) file nil 'quiet))
      (message "org-life-digest: wrote %s" file)
      file)))

;;;###autoload
(defun org-life-digest-refresh ()
  "Regenerate today's digest node and open it."
  (interactive)
  (find-file (org-life-digest-generate)))

(after! org
  (map! :leader
        (:prefix ("o" . "open")
         :desc "Refresh daily digest" "D" #'org-life-digest-refresh)))

(provide 'config-org-digest)
;;; config-org-digest.el ends here
