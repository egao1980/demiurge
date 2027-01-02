;;;; The job, step by step: textkit 1.4.0 gets out of the door. Each step leaves what it
;;;; found in DESK-REMEMBERED for the tests, and tells what it did.

(in-package #:demiurge/desk)

(defparameter *cause* "a backslash is not taken as a separator")

(defparameter *order-by-name*
  "(rule by-name (:better \"name\" ?a ?b) :- (:pending ?a) (:pending ?b) (< ?a ?b))")

(defun impasse (desk kind)
  (find kind (reverse (space:space-impasses (desk-space desk)))
        :key (lambda (impasse) (getf impasse :kind))))

(defun open-impasses (desk)
  (space:space-impasses (desk-space desk) :state :open))

(defun justified (desk key)
  "The entries KEY rests on, as text."
  (let ((why (space:entry-justification (desk-space desk) key)))
    (format nil "~a: ~(~a~) by ~a~@[, from ~{~a~^, ~}~]" (getf why :entry) (getf why :origin)
            (getf why :author)
            (mapcar (lambda (input) (getf input :entry)) (getf why :from)))))

(defun in-one-line (text)
  "TEXT without its line breaks."
  (format nil "~{~a~^ ~}"
          (remove "" (uiop:split-string (string text) :separator '(#\Newline #\Return))
                  :test #'string=)))

(defun open-entry (desk name text)
  "The owner clicks on the item NAME on Home and waits for it on the right side, with TEXT. A
row that moved under the mouse is clicked again, as a person does."
  (let ((owner (desk-terminal desk))
        (title (format nil "│~a" name)))
    (loop repeat 5
          do (click owner (format nil " ~a  " name))
             (when (terminal:tui-wait-for (seat-tui owner) title :timeout 3) (return))
          finally (shows owner title))
    (shows owner text)))

(defun the-desk-opens (desk)
  (open-desk desk)
  (let ((s (desk-space desk)))
    (tell desk "manifest (S1), served over MCP (S2), console over ui-wire (S6)"
          "The owner opens the release desk and sits down at a console"
          (format nil "~a: ~a" (space:space-name s) (space:space-description s))
          (format nil "members: ~{~a~^, ~}" (mapcar #'space:member-name (space:space-members s)))
          (format nil "experts: ~{~a~^, ~}" (space:space-running-experts s)))
    (remember desk :visitor-manifest (told (call-tool desk "visitor" "space" "op" "manifest") "value"))
    (remember desk :visitor-read
              (multiple-value-list (call-tool desk "visitor" "space" "op" "read" "key" "status")))
    (tell desk "the gate (S1), fails closed"
          "A visitor has no role: no rule lets it read, so it may not"
          (format nil "visitor: space op=read key=status => ~a"
                  (in-one-line (told (first (getf (desk-remembered desk) :visitor-read)) "reason"))))
    (settle desk)
    (remember desk :asked-at-opening (length (demiurge:harness-turns s)))
    (remember desk :first-tie (impasse desk :tie))
    (space:space-write s "owner" :space/control/rating *order-by-name*)
    (space:space-write s "owner" :space/control/strategy
                       '((:rank 1 :by "control") (:rank 2 :by "handoff") (:rank 3 :by "focus")
                         (:rank 4 :by "name")))
    (settle desk)
    (tell desk "control board (S5d), impasse (S5e)"
          "All experts want to start and nothing says who is first: a tie. The owner writes a strategy"
          (getf (impasse desk :tie) :text)
          (format nil "impasse 1 is ~(~a~) now" (getf (first (space:space-impasses s)) :state)))
    (space:space-write s "owner" :slots '("monday" "tuesday"))
    (space:space-write s "owner" :machines
                       '((:name "big" :price 5 :speed 100 :hours 2)
                         (:name "small" :price 2 :speed 30 :hours 10)))
    (space:space-write s "owner" :farm/prices '((:what "fix split-path" :cost 9 :seconds 600)))
    (settle desk)))

(defun reports-come-in (desk)
  (let ((s (desk-space desk)))
    (write-over-mcp desk "claude-win" "log"
                    (uiop:read-file-string (merge-pathnames "build.log" *source*)))
    (write-over-mcp desk "claude-win" "reports"
                    '((:job "unit-linux" :platform "linux" :outcome "passed" :why "")
                      (:job "unit-windows" :platform "windows" :outcome "failed" :why "test")
                      (:job "unit-mac" :platform "mac" :outcome "failed" :why "timeout")
                      (:job "docs" :platform "linux" :outcome "failed" :why "oom")))
    (space:space-write s "owner" :tests 212)
    (settle desk)
    (tell desk "claude-win, over the MCP tool space (S2)"
          "The agent on the Windows machine reports four jobs of the release candidate"
          (format nil "reports: ~{~a~^, ~}"
                  (loop for report in (entry desk :reports)
                        collect (format nil "~a ~a" (getf report :job) (getf report :outcome)))))
    (shows (desk-terminal desk) "1 of 4 jobs passed")
    (tell desk "experts of kind function (S5a), rules (S5c), constraints and optimize (S12)"
          "No model is asked: one counts, one decides what to do, one plans, one rents machines"
          (format nil "status: ~a" (entry desk :status))
          (format nil "verdicts: ~{~a~^, ~}"
                  (loop for verdict in (entry desk :verdicts)
                        collect (format nil "~a ~a" (getf verdict :action) (getf verdict :job))))
          (format nil "schedule: ~{~a~^, ~}"
                  (loop for at in (entry desk :schedule)
                        collect (format nil "~a on ~a" (getf at :job) (getf at :slot))))
          (format nil "rent: ~{~a~^, ~}; cost ~{~a~}"
                  (loop for rent in (entry desk :rent)
                        collect (format nil "~a for ~a h" (getf rent :machine) (getf rent :hours)))
                  (entry desk :cost)))
    (open-entry desk "verdicts" "It is marked as a conclusion.")
    (click (desk-terminal desk) "[ How do we know? ]")
    (shows (desk-terminal desk) "by the rule retry")
    (tell desk "origin and justification (S5b), in the console (S6)"
          "How was that concluded? The owner clicks on it"
          (justified desk :verdicts)
          (justified desk :schedule))))

(defun one-gate-on-every-way (desk)
  (let* ((s (desk-space desk))
         (here (nth-value 1 (ignore-errors (space:space-write s "claude-mac" :slots '("today")))))
         (there (told (write-over-mcp desk "claude-mac" "slots" '("today")) "reason"))
         (seat (attach desk "claude-mac")))
    (shows seat "You are claude-mac")
    (click seat "[ All commands ]")
    (shows seat "Command:")
    (type-line seat "write-entry \"slots\" \"(\\\"today\\\")\"")
    (press-enter seat)
    (shows seat "may not change slots")
    (remember desk :refused-here (and (typep here 'space:space-forbidden)
                                      (space:space-forbidden-explanation here)))
    (remember desk :refused-over-mcp there)
    (remember desk :refused-in-the-console (seen seat "may not change slots"))
    (leave seat)
    (tell desk "the gate (S1), the tool space (S2), the console over the wire (S6)"
          "claude-mac wants more time and writes the calendar itself, in three ways. One rule answers all"
          (format nil "in Lisp:        ~a" (in-one-line (getf (desk-remembered desk) :refused-here)))
          (format nil "over MCP:       ~a" (in-one-line there))
          (format nil "in the console: ~a"
                  (string-trim " " (getf (desk-remembered desk) :refused-in-the-console))))))

(defun collab (desk member op &rest arguments)
  "MEMBER calls the tool collab. The desk does not go on when that fails."
  (multiple-value-bind (content failed) (apply #'call-tool desk member "collab" "op" op arguments)
    (when failed (error "collab ~a of ~a failed: ~a" op member (json:encode content)))
    content))

(defun work-is-shared (desk)
  (flet ((task () (first (entry desk :collab/tasks))))
    (collab-protocol:register-host (desk-store desk) "farm-1"
                                   :os "linux" :offers '(:os "linux" :cores 64))
    (collab desk "claude-win" "task-call" "asker" "claude-win" "what" "fix split-path"
            "needs" (mcp:json-object "cores" (mcp:json-object "at-least" 8))
            "by" (vector "cost" "ready") "within" 600)
    (settle desk)
    (tell desk "collab on the space (S3, S7), bids (S10)"
          "The fix is offered to whoever does it best. The build farm is an expert: its rule bids"
          (format nil "collab/tasks: ~a, ~(~a~)" (getf (task) :what) (getf (task) :state))
          (format nil "farm/bids: ~(~s~)" (entry desk :farm/bids)))
    (collab desk "claude-mac" "task-bid" "id" 1 "lane" "claude-mac"
            "offers" (mcp:json-object "cores" 4) "cost" 1 "within" 900)
    (collab desk "claude-win" "task-bid" "id" 1 "lane" "claude-win"
            "offers" (mcp:json-object "cores" 32) "cost" 3 "within" 900)
    (remember desk :bids (getf (task) :bids))
    (collab desk "claude-win" "task-award" "id" 1 "lane" "claude-win")
    (settle desk)
    (remember desk :taker (getf (task) :taker))
    (tell desk "collab, the rule that awards (S10)"
          "Two agents bid too. The cheapest has too few cores, so the rule gives it to the next"
          (format nil "bids: ~{~a~^, ~}"
                  (loop for bid in (getf (desk-remembered desk) :bids)
                        collect (format nil "~a ~a" (getf bid :lane) (getf bid :cost))))
          (format nil "awarded to ~a" (getf (desk-remembered desk) :taker)))
    (collab desk "claude-win" "task-result" "id" 1 "lane" "claude-win" "outcome" "pass"
            "log" "split-path takes a backslash")
    (settle desk)
    (remember desk :task-state (getf (task) :state))))

(defun nobody-knows-the-cause (desk)
  (let ((s (desk-space desk)))
    (space:space-write s "owner" :space/control/goal '("cause"))
    (settle desk)
    (let ((impasse (impasse desk :goal)))
      (remember desk :goal-impasse impasse)
      (tell desk "impasse (S5e), an ACP child (S4), its tool call (S5g), the checker (S5f)"
            "The owner wants to know why it failed, and no expert can say. A model in another process is asked. It reads the log and guesses; the checker does not find that in the log"
            (getf impasse :text)
            (format nil "failed: ~a" (getf (first (getf impasse :failed)) :reason)))
      (space:with-space-member (s "claude-win")
        (bb:write-section (space:impasse-board s (getf impasse :id)) :cause *cause*))
      (remember desk :cause-before (entry desk :cause))
      (space:resolve-impasse s "claude-win" (getf impasse :id))
      (settle desk)
      (tell desk "the workspace of the impasse (S5e)"
            "claude-win works it out beside the board, and the checked answer is merged"
            (format nil "cause: ~a" (entry desk :cause))
            (format nil "impasse ~d is ~(~a~)" (getf impasse :id)
                    (getf (impasse desk :goal) :state))))))

(defun the-notes-are-drafted (desk)
  (let ((s (desk-space desk)))
    (write-over-mcp desk "claude-mac" "memory/project" "Notes are short.")
    (space:space-write s "owner" :brief "Draft the release notes of 1.4.0.")
    (settle desk)
    (remember desk :before-the-handoff (count "writer" (desk-models-asked desk) :test #'string=))
    (space:space-write s "owner" :space/control/handoff
                       '((:to "writer" :why "The cause is known.")))
    (settle desk)
    (remember desk :proposal (find "notes" (space:space-proposals s) :test #'string=
                                                                     :key (lambda (proposal) (getf proposal :entry))))
    (tell desk "handoff (S5d), a native harness turn (S4), its tool call (S5g), the checker (S5f)"
          "The owner hands over to the writer, a model with a script. It looks up what is new and drafts, and forgets what was broken"
          (format nil "proposed by ~a: ~a" (getf (getf (desk-remembered desk) :proposal) :author)
                  (getf (getf (desk-remembered desk) :proposal) :value))
          (format nil "refused: ~(~s~)"
                  (getf (first (last (getf (getf (desk-remembered desk) :proposal) :checks)))
                        :counterexample)))
    (remember desk :refused-impasse (impasse desk :refused))
    (remember desk :second-draft
              (multiple-value-list
               (write-over-mcp desk "claude-mac" "notes" "textkit 1.4.0: a faster search.")))
    (write-over-mcp desk "claude-mac" "notes"
                    (format nil "textkit 1.4.0: split-path, a faster search. Fixed: ~a." *cause*))
    (settle desk)
    (tell desk "claude-mac, over MCP (S2), the same checker (S5f)"
          "claude-mac tries, is refused with the same counterexample, and says it the second time"
          (format nil "notes: ~a" (entry desk :notes))
          (justified desk :notes)
          (format nil "checks: ~(~s~)"
                  (mapcar (lambda (check) (list (getf check :checker) (getf check :verdict)))
                          (getf (space:entry-justification s :notes) :checks))))))

(defun what-is-remembered (desk)
  (remember desk :too-long
            (multiple-value-list
             (write-over-mcp desk "claude-mac" "memory/project"
                             (make-string 81 :initial-element #\x))))
  (tell desk "memory: a block, the chronicle, the scribe (S9)"
        "The agents keep a block of notes, the turns of the writer are on the board, and a reflection expert condenses it all"
        (format nil "memory/project: ~a" (entry desk :memory/project))
        (format nil "memory/chronicle/writer/2: ~a"
                (in-one-line (getf (entry desk :memory/chronicle/writer/2) :text)))
        (format nil "memory/summary: ~a" (entry desk :memory/summary))
        (justified desk :memory/summary)))

(defun what-is-there (desk)
  "What must be the same when the desk is opened again: a plist."
  (let ((s (desk-space desk)))
    (list :board (loop for section in (space:space-sections s)
                       for key = (space:section-key section)
                       collect (list key (space:entry-origin s key) (entry desk key)))
          :chronicle (entry desk :memory/chronicle/writer/1)
          :impasses (space:space-impasses s)
          :proposals (space:space-proposals s)
          :lessons (space:space-lessons s)
          :cases (space:learning-cases s)
          :turns (length (demiurge:harness-turns s))
          :tool-calls (length (space:space-tool-calls s))
          :models-asked (length (desk-models-asked desk))
          :changes-looked-up *changes-looked-up*)))

(defun open-again (desk)
  "Close the desk and open it. Returns what was there before and after."
  (let ((before (what-is-there desk)))
    (close-desk desk)
    (open-desk desk)
    (settle desk)
    (list before (what-is-there desk))))

(defun the-desk-closes-overnight (desk)
  (let ((s nil))
    (remember desk :overnight (open-again desk))
    (setf s (desk-space desk))
    (tell desk "the journal (S1), receipts (S4), recorded tool calls (S5g)"
          "The desk is closed for the night and opened from its journal. Everything is there, and no model is asked again"
          (format nil "~d entries, ~d impasses, ~d turns, ~d tool calls: as before"
                  (count-if #'third (getf (what-is-there desk) :board))
                  (length (space:space-impasses s)) (length (demiurge:harness-turns s))
                  (length (space:space-tool-calls s))))
    (let ((looked-up *changes-looked-up*))
      (space:with-tool-replay (s)
        (space:space-write s "owner" :brief "Draft the release notes again. Say what was fixed.")
        (space:space-write s "owner" :space/control/handoff
                           '((:to "writer" :why "Say what was fixed.")))
        (settle desk))
      (remember desk :looked-up-in-replay (- *changes-looked-up* looked-up)))
    (remember desk :notes-in-replay (list (entry desk :notes) (space:section-author s :notes)))
    (tell desk "replay (S5g) under a harness turn (S4)"
          "The writer is handed the job again. What it looked up yesterday is answered from the record"
          (format nil "library/changes ran ~d time~:p more"
                  (getf (desk-remembered desk) :looked-up-in-replay))
          (format nil "notes, by ~a: ~a" (space:section-author s :notes) (entry desk :notes)))))

(defparameter *memory-rule*
  "(rule memory (:verdict ?job \"more-memory\") :- (:report ?job ?platform \"failed\" \"oom\"))")

(defun the-desk-learns (desk)
  (let ((s (desk-space desk))
        (owner (desk-terminal desk)))
    (open-entry desk "verdicts" "It is marked as a conclusion.")
    (click owner "[ This is wrong... ]")
    (shows owner "What is wrong with it")
    (type-line owner "The docs job ran out of memory.")
    (press-tab owner)
    (press-tab owner)
    (type-line owner "docs")
    (press-tab owner)
    (type-line owner "more-memory")
    (click owner "[ Say so ]")
    (shows owner "owner said verdicts is wrong.")
    (let ((case (getf (first (last (space:learning-cases s :expert "triage"))) :case)))
      (remember desk :case case)
      (tell desk "a correction, in the console (S6, S11)"
            "Triage has nothing to say on the docs job. The owner says what is missing, and that is a case now"
            (format nil "~a: ~a" case
                    (getf (first (last (space:learning-cases s :expert "triage"))) :reason)))
      (call-tool desk "claude-win" "space" "op" "propose" "expert" "triage" "text" *memory-rule*
                 "cases" (vector case) "reason" "A job that ran out of memory.")
      (call-tool desk "claude-win" "space" "op" "trial" "id" 1)
      (remember desk :own-lesson
                (multiple-value-list (call-tool desk "claude-win" "space" "op" "accept" "id" 1)))
      (remember desk :before-accepting (entry desk :verdicts))
      (click owner "Suggestions (1)")
      (click owner "1  passed its trial")
      (tell desk "a lesson over MCP (S2, S11)"
            "claude-win proposes a rule and tries it on the cases. It may not accept it"
            *memory-rule*
            (format nil "trial: ~(~a~)" (getf (first (space:space-lessons s)) :state)))
      (click owner "[ Put in force ]")
      (shows owner "in force by owner")
      (settle desk)
      (click owner " Home")
      (shows owner "What is here")
      (remember desk :conflict (list (entry desk :schedule) (entry desk :schedule/conflict)))
      (tell desk "the lesson in force: rules (S5c) feed constraints (S12)"
            "The owner accepts it. Triage has its verdict, and now there are more jobs than slots: the plan is withdrawn, with the reason"
            (format nil "verdicts: ~{~a~^, ~}"
                    (loop for verdict in (entry desk :verdicts)
                          collect (format nil "~a ~a" (getf verdict :action) (getf verdict :job))))
            (format nil "schedule: ~a" (or (entry desk :schedule) "none"))
            (format nil "schedule/conflict: ~d reasons, the first: ~(~a~) ~a ~(~s~)"
                    (length (entry desk :schedule/conflict))
                    (getf (first (entry desk :schedule/conflict)) :reason)
                    (getf (first (entry desk :schedule/conflict)) :constraint)
                    (getf (first (entry desk :schedule/conflict)) :because)))
      (space:space-write s "owner" :slots '("monday" "tuesday" "wednesday"))
      (settle desk)
      (remember desk :three-slots (list (entry desk :schedule) (entry desk :schedule/conflict)))
      (write-over-mcp desk "claude-win" "reports"
                      '((:job "unit-linux" :platform "linux" :outcome "passed" :why "")
                        (:job "unit-windows" :platform "windows" :outcome "passed" :why "")
                        (:job "unit-mac" :platform "mac" :outcome "passed" :why "")
                        (:job "docs" :platform "linux" :outcome "failed" :why "oom")))
      (settle desk)
      (tell desk "retraction (S5c) through the chain (S5a, S12)"
            "A third slot, and the plan is back. Then the fix is in and two jobs pass: what was concluded from their failure goes"
            (format nil "before: ~{~a~^, ~}"
                    (loop for at in (first (getf (desk-remembered desk) :three-slots))
                          collect (format nil "~a on ~a" (getf at :job) (getf at :slot))))
            (format nil "status: ~a" (entry desk :status))
            (format nil "verdicts: ~{~a~^, ~}"
                    (loop for verdict in (entry desk :verdicts)
                          collect (format nil "~a ~a" (getf verdict :action) (getf verdict :job))))
            (format nil "schedule: ~{~a~^, ~}"
                    (loop for at in (entry desk :schedule)
                          collect (format nil "~a on ~a" (getf at :job) (getf at :slot))))))))

(defun the-release (desk)
  (let* ((owner (desk-terminal desk))
         (answer '())
         (asking (bt2:make-thread
                  (lambda ()
                    (setf answer (multiple-value-list
                                  (write-over-mcp desk "claude-win" "release"
                                                  "textkit 1.4.0 is out"))))
                  :name "claude-win")))
    (shows owner "Needs you (1)")
    (shows owner "[ Allow ]")
    (remember desk :release-before (entry desk :release))
    (tell desk "an approval (S2), in the console (S6)"
          "claude-win wants to release. The policy asks a person, so its call waits"
          (format nil "~{~a~^ ~}"
                  (loop for line in (member-if (lambda (line) (search "claude-win asks" line))
                                               (screen owner))
                        until (search "[ Allow ]" line)
                        collect (string-trim " " (subseq line 0 (position #\│ line))))))
    (click owner "[ Allow ]")
    (shows owner "Nothing needs you.")
    (bt2:join-thread asking)
    (remember desk :release-answer answer)
    (settle desk)
    (shows owner "claude-win concluded [ release ]: textkit 1.4.0 is out")
    (tell desk "the gate (S1)"
          "The owner approves, and the call of claude-win ends"
          (justified desk :release)
          (format nil "release: ~a" (entry desk :release)))))

(defun the-record (desk)
  (remember desk :at-the-end (open-again desk))
  (let* ((s (desk-space desk))
         (key " release  ")
         (here (find-if (lambda (line) (search key line))
                        (console-here desk "textkit 1.4.0 is out"))))
    (shows (desk-terminal desk) "textkit 1.4.0 is out")
    (remember desk :two-consoles (list here (seen (desk-terminal desk) key)))
    (tell desk "the journal, once more"
          "The desk is opened a last time. This is who did what"
          (format nil "no model: ~{~a~^; ~}"
                  (loop for key in '(:status :verdicts :schedule :rent :cost)
                        collect (justified desk key)))
          (format nil "checked: ~a" (justified desk :notes))
          (format nil "learned: ~{~a~^, ~}"
                  (loop for lesson in (space:space-lessons s :state :accepted)
                        collect (format nil "~a, by ~a, accepted by ~a" (getf lesson :entry)
                                        (getf lesson :by) (getf lesson :decided-by))))
          (format nil "models asked: ~{~a~^, ~}"
                  (loop for turn in (demiurge:harness-turns s) collect (getf turn :expert)))
          (format nil "tools run: ~{~a~^, ~}"
                  (mapcar #'space:tool-call-tool (space:space-tool-calls s)))
          (format nil "a console in this process says the same: ~a" (string-trim " │" here)))))

(defparameter *steps*
  '(the-desk-opens reports-come-in one-gate-on-every-way work-is-shared nobody-knows-the-cause
    the-notes-are-drafted what-is-remembered the-desk-closes-overnight the-desk-learns
    the-release the-record))

(defun work (desk)
  "The whole job."
  (dolist (step *steps*) (funcall step desk)))
