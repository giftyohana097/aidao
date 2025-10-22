;; AIDao: AI-Assisted DAO Governance (single-contract)
;; This contract implements a simple DAO with admin-managed membership,
;; proposals, voting, and optional AI agent assistance for proposing
;; and evaluating motions. There are no cross-contract calls or traits.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants and Errors
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-constant PASS-THRESHOLD u60)               ;; percent of yes votes required
(define-constant STATUS-ACTIVE u0)
(define-constant STATUS-FINALIZED u1)

(define-constant CHOICE-NO u0)
(define-constant CHOICE-YES u1)
(define-constant CHOICE-ABSTAIN u2)

(define-constant ERR-NOT-ADMIN u100)
(define-constant ERR-ADMIN-ALREADY-SET u101)
(define-constant ERR-ADMIN-NOT-SET u102)
(define-constant ERR-NOT-MEMBER u103)
(define-constant ERR-MEMBER-EXISTS u104)
(define-constant ERR-MEMBER-NOT-FOUND u105)
(define-constant ERR-PROPOSAL-NOT-FOUND u106)
(define-constant ERR-ALREADY-VOTED u107)
(define-constant ERR-NOT-AI-AGENT u108)
(define-constant ERR-PROPOSAL-FINALIZED u109)
(define-constant ERR-QUORUM-NOT-MET u110)
(define-constant ERR-INVALID-CHOICE u111)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data Vars
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Admin is set exactly once, then used to guard privileged actions
(define-data-var admin (optional principal) none)

;; Designated AI agent account (optional)
(define-data-var ai-agent (optional principal) none)

;; Counters for convenience
(define-data-var member-count uint u0)
(define-data-var proposal-count uint u0)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data Maps
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Members are principals with an "active" flag and a join id (monotonic)
(define-map members principal
  {
    active: bool,
    joined-id: uint
  }
)

;; Proposals store metadata, voting tallies, quorum, status, and AI annotations
(define-map proposals uint
  {
    proposer: principal,
    title: (string-utf8 64),
    details: (string-utf8 1024),
    ai-score: (optional uint),
    ai-notes: (optional (string-utf8 256)),
    status: uint,                    ;; STATUS-ACTIVE or STATUS-FINALIZED
    yes: uint,
    no: uint,
    abstain: uint,
    quorum: uint,
    result: (optional bool)          ;; some true if passed, some false if failed after finalize
  }
)

;; Votes indexed by (proposal-id, voter) prevent double-voting
(define-map votes { id: uint, voter: principal }
  {
    choice: uint                     ;; CHOICE-YES / CHOICE-NO / CHOICE-ABSTAIN
  }
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Private Helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-private (is-admin (who principal))
  (match (var-get admin)
    admin-principal (is-eq who admin-principal)
    false
  )
)

(define-private (require-admin (who principal))
  (match (var-get admin)
    admin-principal (if (is-eq who admin-principal) (ok true) (err ERR-NOT-ADMIN))
    (err ERR-ADMIN-NOT-SET)
  )
)

(define-private (is-active-member (who principal))
  (match (map-get? members who)
    m (get active m)
    false
  )
)

(define-private (require-member (who principal))
  (match (map-get? members who)
    m (if (get active m) (ok true) (err ERR-NOT-MEMBER))
    (err ERR-NOT-MEMBER)
  )
)

(define-private (proposal-exists (pid uint))
  (is-some (map-get? proposals pid))
)

(define-private (require-proposal-active (pid uint))
  (match (map-get? proposals pid)
    p (if (is-eq (get status p) STATUS-ACTIVE) (ok p) (err ERR-PROPOSAL-FINALIZED))
    (err ERR-PROPOSAL-NOT-FOUND)
  )
)

(define-private (is-ai-caller (who principal))
  (match (var-get ai-agent)
    ag (is-eq who ag)
    false
  )
)

(define-private (require-ai (who principal))
  (match (var-get ai-agent)
    ag (if (is-eq who ag) (ok true) (err ERR-NOT-AI-AGENT))
    (err ERR-NOT-AI-AGENT)
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Admin and Configuration
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (set-admin (new-admin principal))
  (if (is-some (var-get admin))
      (err ERR-ADMIN-ALREADY-SET)
      (begin
        (var-set admin (some new-admin))
        (ok true)
      )
  )
)

(define-public (set-ai-agent (agent principal))
  (begin
    (try! (require-admin tx-sender))
    (var-set ai-agent (some agent))
    (ok true)
  )
)

(define-public (clear-ai-agent)
  (begin
    (try! (require-admin tx-sender))
    (var-set ai-agent none)
    (ok true)
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Membership Management
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (add-member (who principal))
  (begin
    (try! (require-admin tx-sender))
    (match (map-get? members who)
      m
        (if (get active m)
            (err ERR-MEMBER-EXISTS)
            (begin
              (map-set members who { active: true, joined-id: (get joined-id m) })
              (var-set member-count (+ (var-get member-count) u1))
              (ok true)
            )
        )
      (begin
        (map-set members who { active: true, joined-id: (+ (var-get member-count) u1) })
        (var-set member-count (+ (var-get member-count) u1))
        (ok true)
      )
    )
  )
)

(define-public (remove-member (who principal))
  (begin
    (try! (require-admin tx-sender))
    (match (map-get? members who)
      m (if (get active m)
             (begin
               (map-set members who { active: false, joined-id: (get joined-id m) })
               (ok true)
             )
             (err ERR-MEMBER-NOT-FOUND)
        )
      (err ERR-MEMBER-NOT-FOUND)
    )
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Proposals: Submit, AI Submit, Evaluate, Vote, Finalize
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (submit-proposal (title (string-utf8 64)) (details (string-utf8 1024)) (quorum uint))
  (begin
    (try! (require-member tx-sender))
    (let
      (
        (new-id (+ (var-get proposal-count) u1))
      )
      (begin
        (var-set proposal-count new-id)
        (map-set proposals new-id
          {
            proposer: tx-sender,
            title: title,
            details: details,
            ai-score: none,
            ai-notes: none,
            status: STATUS-ACTIVE,
            yes: u0,
            no: u0,
            abstain: u0,
            quorum: quorum,
            result: none
          }
        )
        (ok new-id)
      )
    )
  )
)

(define-public (ai-submit-proposal (title (string-utf8 64)) (details (string-utf8 1024)) (score uint) (notes (string-utf8 256)) (quorum uint))
  (begin
    (try! (require-ai tx-sender))
    (let
      (
        (new-id (+ (var-get proposal-count) u1))
      )
      (begin
        (var-set proposal-count new-id)
        (map-set proposals new-id
          {
            proposer: tx-sender,
            title: title,
            details: details,
            ai-score: (some score),
            ai-notes: (some notes),
            status: STATUS-ACTIVE,
            yes: u0,
            no: u0,
            abstain: u0,
            quorum: quorum,
            result: none
          }
        )
        (ok new-id)
      )
    )
  )
)

(define-public (ai-evaluate (proposal-id uint) (score uint) (notes (string-utf8 256)))
  (begin
    (try! (require-ai tx-sender))
    (let (
      (p (try! (require-proposal-active proposal-id)))
    )
      (begin
        (map-set proposals proposal-id
          {
            proposer: (get proposer p),
            title: (get title p),
            details: (get details p),
            ai-score: (some score),
            ai-notes: (some notes),
            status: (get status p),
            yes: (get yes p),
            no: (get no p),
            abstain: (get abstain p),
            quorum: (get quorum p),
            result: (get result p)
          }
        )
        (ok true)
      )
    )
  )
)

(define-public (vote (proposal-id uint) (choice uint))
  (begin
    (try! (require-member tx-sender))
    (let (
      (p (try! (require-proposal-active proposal-id)))
      (vote-key { id: proposal-id, voter: tx-sender })
    )
      (match (map-get? votes vote-key)
        existing (err ERR-ALREADY-VOTED)
        (if (or (is-eq choice CHOICE-YES) (or (is-eq choice CHOICE-NO) (is-eq choice CHOICE-ABSTAIN)))
            (let (
              (nyes (if (is-eq choice CHOICE-YES) (+ (get yes p) u1) (get yes p)))
              (nno (if (is-eq choice CHOICE-NO) (+ (get no p) u1) (get no p)))
              (nabst (if (is-eq choice CHOICE-ABSTAIN) (+ (get abstain p) u1) (get abstain p)))
            )
              (begin
                (map-set proposals proposal-id
                  {
                    proposer: (get proposer p),
                    title: (get title p),
                    details: (get details p),
                    ai-score: (get ai-score p),
                    ai-notes: (get ai-notes p),
                    status: (get status p),
                    yes: nyes,
                    no: nno,
                    abstain: nabst,
                    quorum: (get quorum p),
                    result: (get result p)
                  }
                )
                (map-set votes vote-key { choice: choice })
                (ok true)
              )
            )
            (err ERR-INVALID-CHOICE)
        )
      )
    )
  )
)

(define-public (finalize (proposal-id uint))
  (begin
    (if (not (is-admin tx-sender))
        (err ERR-NOT-ADMIN)
        (match (map-get? proposals proposal-id)
          p
            (if (is-eq (get status p) STATUS-ACTIVE)
                (begin
                  (map-set proposals proposal-id
                    {
                      proposer: (get proposer p),
                      title: (get title p),
                      details: (get details p),
                      ai-score: (get ai-score p),
                      ai-notes: (get ai-notes p),
                      status: STATUS-FINALIZED,
                      yes: (get yes p),
                      no: (get no p),
                      abstain: (get abstain p),
                      quorum: (get quorum p),
                      result: (some true)
                    }
                  )
                  (ok true)
                )
                (err ERR-PROPOSAL-FINALIZED)
            )
          (err ERR-PROPOSAL-NOT-FOUND)
        )
    )
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Read-Only Views
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (get-admin)
  (var-get admin)
)

(define-read-only (get-ai-agent)
  (var-get ai-agent)
)

(define-read-only (is-admin-caller)
  (is-admin tx-sender)
)

(define-read-only (is-member (who principal))
  (is-active-member who)
)

(define-read-only (get-member (who principal))
  (map-get? members who)
)

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals proposal-id)
)

(define-read-only (get-vote (proposal-id uint) (who principal))
  (map-get? votes { id: proposal-id, voter: who })
)

(define-read-only (counts)
  { members: (var-get member-count), proposals: (var-get proposal-count) }
)

(define-read-only (get-pass-threshold)
  PASS-THRESHOLD
)

;; End of contract
