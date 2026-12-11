;;; ttrpg-oracle.el --- 2d6 Collaborative Solo TTRPG Oracle -*- lexical-binding: t; -*-

(defgroup ttrpg-oracle nil
  "2d6 solo TTRPG Oracle helper for agent-shell."
  :group 'games)

(defcustom ttrpg-oracle-action-words
  '("Scheme" "Withdraw" "Persevere" "Betray"
    "Clash" "Abandon" "Serve" "Secure"
    "Weaken" "Investigate" "Begin" "Arrive"
    "Initiate" "Hold" "Move" "Affect"
    "Create" "Focus" "Coordinate" "Change"
    "Swear" "Uncover" "Resist" "Defend"
    "Avenge" "Breach" "Await" "Debate"
    "Guard" "Aid" "Impress" "Support"
    "Defeat" "Uphold" "Take" "Follow"
    "Control" "Falter" "Oppose" "Construct"
    "Break" "Suppress" "Capture" "Locate"
    "Risk" "Hunt" "Overwhelm" "Endure"
    "Surrender" "Share" "Challenge" "Release"
    "Inspect" "Destroy" "Acquire" "Lose"
    "Raid" "Avoid" "Protect" "Reduce"
    "Evade" "Reject" "Finish" "Escalate"
    "Assault" "Demand" "Strengthen" "Distract"
    "Deflect" "Explore" "Restore" "Journey"
    "Threaten" "Bolster" "Advance" "Escort"
    "Attack" "Seize" "Command" "Learn"
    "Leave" "Mourn" "Refuse" "Communicate"
    "Preserve" "Reveal" "Find" "Depart"
    "Manipulate" "Gather" "Deliver" "Search"
    "Remove" "Defy" "Hide" "Charge"
    "Eliminate" "Transform" "Fortify" "Summon")
  "Action prompt words for doubles / open-ended Oracle inspiration."
  :type '(repeat string))

(defcustom ttrpg-oracle-theme-words
  '("Risk" "Barrier" "Stranger" "Rival"
    "Ability" "Creation" "Passage" "Problem"
    "Price" "Decay" "Land" "Idea"
    "Ally" "Trade" "Creature" "Revenge"
    "Battle" "Bond" "Disease" "Health"
    "Safety" "Hope" "Advantage" "Fellowship"
    "Survival" "Superstition" "Blood" "Enemy"
    "Weapon" "Peace" "Language" "Religion"
    "Wound" "Deception" "Rumor" "Spirit"
    "Shelter" "History" "Weakness" "Fame"
    "Leader" "World" "Greed" "Desolation"
    "Fear" "Vow" "Family" "Strength"
    "Time" "Protection" "Resource" "Knowledge"
    "Duty" "Nature" "Structure" "Truth"
    "Secret" "Opinion" "Dream" "Quest"
    "Innocence" "Burden" "Community" "Pride"
    "Renown" "Vengeance" "War" "Loss"
    "Direction" "Opportunity" "Portent" "Law"
    "Death" "Faction" "Prize" "Path"
    "Honor" "Danger" "Destiny" "Warning"
    "Labor" "Corruption" "Momentum" "Relationship"
    "Solution" "Freedom" "Power" "Wealth"
    "Tool" "Debt" "Memory" "Home"
    "Balance" "Hate" "Ruin" "Strategy"
    "Love" "Possession" "Mysticism" "Supply")
  "Theme prompt words for doubles / open-ended Oracle inspiration."
  :type '(repeat string))

(defcustom ttrpg-oracle-descriptor-words
  '("Small" "Inhabited" "Fertile" "Expansive"
    "Collapsed" "Defended" "Diverse" "Toxic"
    "Protected" "Active" "Sheltered" "High"
    "Infested" "Bloody" "Destroyed" "Sacred"
    "Misty" "Dying" "Open" "Low"
    "Towering" "Grim" "Exposed" "Forsaken"
    "Light" "Shrouded" "Contested" "Fallen"
    "Marked" "Dead" "Blighted" "Shadowy"
    "Crafted" "Sealed" "Rugged" "Unstable"
    "Remote" "Flooded" "Unnatural" "Hidden"
    "Deep" "Withered" "Secret" "Haunted"
    "Captured" "Lush" "Dark" "Buried"
    "Ruined" "Fortified" "Sunken" "Damaged"
    "Safe" "Beautiful" "Abundant" "Ancient"
    "Precious" "Blocked" "Raided" "Scarred"
    "Abandoned" "Desolate" "Suspended" "Elevated"
    "Inaccessible" "Deadly" "Hostile" "Forgotten"
    "Barren" "Massive" "Empty" "Preserved"
    "Guarded" "Hallowed" "Overgrown" "Trapped"
    "Impassable" "Confined" "Chaotic" "Mystic"
    "Corrupted" "Unusual" "Peaceful" "Natural"
    "Foreboding" "Mysterious" "Broken" "Treacherous"
    "Wild" "Strange" "Ensnaring" "Watery"
    "Fragile" "Depleted" "Frozen" "Moving"
    "Isolated" "Crowded" "Ravaged" "Foul")
  "Descripter prompt words for doubles / open-ended Oracle inspiration."
  :type '(repeat string))

(defcustom ttrpg-oracle-focus-words
  '("Bridge" "Monument" "Portal" "Caravan"
    "Being" "Terrain" "Route" "Void"
    "Archive" "Battlefield" "Hazard" "Fire"
    "Gap" "Stone" "Habitat" "Smell"
    "Message" "Shortcut" "Trail" "Remains"
    "Denizen" "Symbol" "Illusion" "Artifact"
    "Commodity" "Ambush" "Refuge" "Energy"
    "Vegetation" "Water" "Relic" "Puzzle"
    "Rubble" "Viewpoint" "Span" "Equipment"
    "Rendezvous" "Environment" "Formation" "Discovery"
    "Hideaway" "Excavation" "Nest" "Apparition"
    "Vault" "Person" "Treasure" "Remnant"
    "Crossing" "Gathering" "Prominence" "Guardian"
    "Camp" "Enclosure" "Predator" "Shrine"
    "Inhabitant" "Ritual" "Trap" "Barricade"
    "Landscape" "Weather" "People" "Insects"
    "Boundary" "Precipice" "Tracks" "Waterway"
    "Entry" "Opening" "Combatant" "Material"
    "Grave" "Rift" "Storage" "Worksite"
    "Beast" "Bones" "Riches" "Mire"
    "Construction" "Transport" "Anomaly" "Lair"
    "Iron" "Territory" "Outpost" "Obstacle"
    "Threshold" "Clearing" "Settlement" "Wood"
    "Sound" "Hole" "Cultivation" "Animal"
    "Debris" "Growth" "Craftwork" "Corpse")
  "Focus prompt words for doubles / open-ended Oracle inspiration."
  :type '(repeat string))

(defconst ttrpg-oracle--uses-alist
  '(("Goal or Event"      ttrpg-oracle-action-words ttrpg-oracle-theme-words)
    ("Character Activity" ttrpg-oracle-action-words)
    ("Conversation Topic" ttrpg-oracle-theme-words)
    ("Location Aspect"    ttrpg-oracle-descriptor-words)
    ("Clue"               ttrpg-oracle-focus-words)
    ("Journey Waypoint"   ttrpg-oracle-descriptor-words ttrpg-oracle-focus-words)
    ("Quest"              ttrpg-oracle-action-words ttrpg-oracle-descriptor-words ttrpg-oracle-focus-words))
  "Mapping oracle use to list of oracle word tables.")

(defconst ttrpg-oracle--odds-alist
  '(("Very Unlikely (-2)" . -2)
    ("Unlikely (-1)"      . -1)
    ("Even (0)"           .  0)
    ("Likely (+1)"        .  1)
    ("Very Likely (+2)"   .  2))
  "Mapping of likelihood labels to primary die modifiers.")

(defun ttrpg-oracle--random-word (word-list)
  "Return a random element from WORD-LIST."
  (nth (random (length word-list)) word-list))

(defun ttrpg-oracle--roll-tables (tables)
  "Pick one random word from each symbol in TABLES and join with \" / \"."
  (mapconcat (lambda (tbl)
               (ttrpg-oracle--random-word (symbol-value tbl)))
             tables
             " / "))

(defun ttrpg-oracle--percentile-tables ()
  "Roll d100 (1-100) and return a list of word-table symbols per the percentile table."
  (let ((roll (1+ (random 100))))
    (cond
     ((<= roll 20) '(ttrpg-oracle-action-words ttrpg-oracle-theme-words))
     ((<= roll 40) '(ttrpg-oracle-descriptor-words ttrpg-oracle-focus-words))
     ((<= roll 55) '(ttrpg-oracle-action-words ttrpg-oracle-focus-words))
     ((<= roll 70) '(ttrpg-oracle-descriptor-words ttrpg-oracle-focus-words))
     ((<= roll 85) '(ttrpg-oracle-action-words ttrpg-oracle-descriptor-words ttrpg-oracle-focus-words))
     (t            '(ttrpg-oracle-action-words ttrpg-oracle-descriptor-words ttrpg-oracle-theme-words)))))

(defun ttrpg-oracle--resolve (d1 d2 mod)
  "Resolve primary die D1, secondary die D2, and modifier MOD."
  (let* ((total (+ d1 mod))
         (is-yes (>= total 4))
         (doubles (= d1 d2)))
    (cond
     ((and (= d1 1) (= d2 1)) "No, and...")
     ((and (= d1 6) (= d2 6)) "Yes, but...")
     ((and doubles is-yes)    "Yes, and...")
     ((and doubles (not is-yes)) "No, but...")
     (is-yes                  "Yes")
     (t                       "No"))))

;;;###autoload
(defun ttrpg-oracle (odds-label &optional include-words)
  "Roll the 2d6 collaborative Oracle with ODDS-LABEL and insert at point.
With prefix arg INCLUDE-WORDS (C-u), also roll Action/Theme prompt words.
Doubles automatically include Action/Theme prompt words."
  (interactive
   (list (completing-read "Odds: " (mapcar #'car ttrpg-oracle--odds-alist) nil t nil nil "Even (0)")
         current-prefix-arg))
  (let* ((mod (cdr (assoc odds-label ttrpg-oracle--odds-alist)))
         (d1 (1+ (random 6)))
         (d2 (1+ (random 6)))
         (doubles (= d1 d2))
         (verdict (ttrpg-oracle--resolve d1 d2 mod))
         (mod-str (cond ((> mod 0) (format "+%d" mod))
                        ((< mod 0) (format "%d" mod))
                        (t "0")))
         (words-str (when (or doubles include-words)
                      (format " | Prompt: %s / %s"
                              (ttrpg-oracle--random-word ttrpg-oracle-action-words)
                              (ttrpg-oracle--random-word ttrpg-oracle-theme-words))))
         (output (format "[Oracle (%s): d1=%d(%s)->%d, d2=%d => %s%s]"
                         (car (split-string odds-label " ("))
                         d1 mod-str (+ d1 mod) d2 verdict (or words-str ""))))
    (if buffer-read-only
        (progn
          (kill-new output)
          (message "%s (copied to kill-ring)" output))
      (insert output))))

;;;###autoload
(defun ttrpg-oracle-words (&optional use-prompt)
  "Insert random Oracle prompt words at point based on a d100 table.
With prefix arg USE-PROMPT (C-u), prompt for a specific context from
`ttrpg-oracle--uses-alist' instead of rolling d100."
  (interactive "P")
  (let* ((choice (when use-prompt
                   (completing-read "Oracle Use: "
                                    (mapcar #'car ttrpg-oracle--uses-alist)
                                    nil t)))
         (tables (if choice
                     (cdr (assoc choice ttrpg-oracle--uses-alist))
                   (ttrpg-oracle--percentile-tables)))
         (words  (ttrpg-oracle--roll-tables tables))
         (output (if choice
                     (format "[Oracle (%s): %s]" choice words)
                   (format "[Oracle Words: %s]" words))))
    (if buffer-read-only
        (progn
          (kill-new output)
          (message "%s (copied to kill-ring)" output))
      (insert output))))

;;;###autoload
(defun ttrpg-update-recap (&optional num-exchanges)
  "Extract the last NUM-EXCHANGES (default 3) of User/Agent turns from the
latest .agent-shell transcript, omitting ### Tool blocks and GLOBAL footer lines,
into Session-recap.md and open it for inspection."
  (interactive "P")
  (let* ((exchanges (or num-exchanges 3))
         (max-headings (* exchanges 2))
         (root (locate-dominating-file default-directory ".agent-shell"))
         (transcript-dir (and root (expand-file-name ".agent-shell/transcripts" root)))
         (files (and transcript-dir
                     (directory-files transcript-dir t "\\.md\\'" t)))
         (latest (car (sort files (lambda (a b)
                                    (time-less-p (nth 5 (file-attributes b))
                                                 (nth 5 (file-attributes a)))))))
         (subdirs (and root
                       (seq-filter
                        (lambda (f)
                          (and (file-directory-p f)
                               (not (string-prefix-p "." (file-name-nondirectory f)))))
                        (directory-files root t nil t))))
         (sorted-subdirs (sort subdirs (lambda (a b)
                                         (time-less-p (nth 5 (file-attributes b))
                                                      (nth 5 (file-attributes a))))))
         (campaign-names (mapcar #'file-name-nondirectory sorted-subdirs))
         (cmd-re (concat "ttrpg_io\\.sh[ \t]+"
                         (regexp-opt '("list_campaigns" "new_campaign" "init_session" "load_session" "list_chunks" "read_chunk" "find_node" "add_npc" "update_npc" "remove_npc" "log_event" "save_state"))
                         "[ \t]+[\"']?\\([^\"' \n\r]+\\)[\"']?"))
         (turn-re (concat "^## " (regexp-opt '("User" "Agent")) "\\b"))
         detected-campaign
         target-dir
         recap-file)
    (unless latest
      (user-error "No transcript files found in .agent-shell/transcripts"))
    (with-temp-buffer
      (insert-file-contents latest)
      ;; 0. Scan for ./ttrpg_io.sh <subcommand> "<CAMPAIGN>" before stripping ### Tool blocks
      (goto-char (point-min))
      (while (re-search-forward cmd-re nil t)
        (let ((candidate (match-string 1)))
          (when (member candidate campaign-names)
            (setq detected-campaign candidate))))
      ;; 1. Remove all '### Tool...' sections up to the next '##' or '###' heading
      (goto-char (point-min))
      (while (re-search-forward "^### Tool\\b" nil t)
        (let ((start (match-beginning 0))
              (end (if (re-search-forward "^##[# ]" nil t)
                       (match-beginning 0)
                     (point-max))))
          (delete-region start end)
          (goto-char start)))
      ;; 2. Find all '## User' and '## Agent' positions; keep only the last N exchanges
      (goto-char (point-min))
      (let (positions)
        (while (re-search-forward turn-re nil t)
          (push (match-beginning 0) positions))
        (setq positions (nreverse positions))
        (unless positions
          (user-error "No '## User' or '## Agent' headings found in %s" latest))
        (let ((cut-pos (if (> (length positions) max-headings)
                           (nth (- (length positions) max-headings) positions)
                         (car positions))))
          (delete-region (point-min) cut-pos)))
      ;; 3. Strip the 4 GLOBAL footer lines regardless of Markdown formatting (*, `, -, spaces)
      (goto-char (point-min))
      (while (re-search-forward
              "^[ \t>*-]*[`*]*\\(?:ACTIVE_CHUNK\\|PC\\|PARTY\\|WORLD\\)[`*]*:[ \t]*.*\$"
              nil t)
        (delete-region (line-beginning-position)
                       (min (point-max) (1+ (line-end-position)))))
      ;; Clean up any empty ``` code fences or horizontal rules left around the stripped block
      (goto-char (point-min))
      (while (re-search-forward "^```[a-zA-Z]*[ \t]*\n+```[ \t]*\n?" nil t)
        (replace-match ""))
      (goto-char (point-min))
      (while (re-search-forward "^---[ \t]*\n\\{2,\\}" nil t)
        (replace-match ""))
      ;; 4. Collapse 3+ consecutive blank lines left behind into 2 newlines
      (goto-char (point-min))
      (while (re-search-forward "\n\\{3,\\}" nil t)
        (replace-match "\n\n"))
      ;; 5. Resolve target directory (auto-detected -> single folder -> prompt with default)
      (setq target-dir
            (cond
             (detected-campaign
              (expand-file-name detected-campaign root))
             ((null campaign-names) root)
             ((= (length campaign-names) 1)
              (expand-file-name (car campaign-names) root))
             (t
              (let ((choice (completing-read
                             (format "Campaign (default %s): " (car campaign-names))
                             campaign-names nil t nil nil (car campaign-names))))
                (expand-file-name choice root)))))
      (setq recap-file (expand-file-name "Session-recap.md" target-dir))
      ;; 6. Prepend header and write to Session-recap.md
      (goto-char (point-min))
      (insert "# Session Recap (Recent Exchanges)\n\n")
      (write-region (point-min) (point-max) recap-file))
    ;; 7. Open/refresh Session-recap.md in another window for quick manual inspection
    (let ((buf (find-file-noselect recap-file)))
      (with-current-buffer buf
        (revert-buffer t t t))
      (pop-to-buffer buf))
    (message "Updated %s from %s%s"
             (file-relative-name recap-file root)
             (file-name-nondirectory latest)
             (if detected-campaign " (auto-detected)" ""))))

(provide 'ttrpg-oracle)
;;; ttrpg-oracle.el ends here
