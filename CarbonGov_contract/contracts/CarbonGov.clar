;; title: CarbonGov
;; version: 1.0.0
;; summary: Carbon reduction strategy governance contract
;; description:
;;   Oracle-fed emissions data and participatory climate policy voting.
;;   Authorized oracles submit on-chain emissions readings; governance token
;;   holders create and vote on climate policies; policies that reach quorum
;;   and a majority are marked as passed for off-chain execution.

;; ============================================================
;; Constants
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)

;; Error codes
(define-constant ERR-NOT-OWNER             (err u100))
(define-constant ERR-NOT-ORACLE            (err u101))
(define-constant ERR-ORACLE-EXISTS         (err u102))
(define-constant ERR-ORACLE-NOT-FOUND      (err u103))
(define-constant ERR-POLICY-NOT-FOUND      (err u104))
(define-constant ERR-POLICY-CLOSED         (err u105))
(define-constant ERR-ALREADY-VOTED         (err u106))
(define-constant ERR-ZERO-WEIGHT           (err u107))
(define-constant ERR-INVALID-PERIOD        (err u108))
(define-constant ERR-INVALID-THRESHOLD     (err u109))
(define-constant ERR-NOT-EXPIRED           (err u110))
(define-constant ERR-ALREADY-FINALIZED     (err u111))
(define-constant ERR-INSUFFICIENT-TOKENS   (err u112))
(define-constant ERR-NOT-MEMBER            (err u113))
(define-constant ERR-MEMBER-EXISTS         (err u114))

;; Voting outcome labels
(define-constant OUTCOME-PENDING  u0)
(define-constant OUTCOME-PASSED   u1)
(define-constant OUTCOME-FAILED   u2)

;; ============================================================
;; Data Variables
;; ============================================================

;; Governance parameters (owner-adjustable)
(define-data-var quorum-threshold    uint u51)  ;; % of total voting weight required
(define-data-var voting-period       uint u1440) ;; blocks a proposal stays open (~10 days at ~10 min/block)

;; Auto-increment counters
(define-data-var next-policy-id   uint u1)
(define-data-var next-emission-id uint u1)

;; Total governance tokens issued (sum of all member balances)
(define-data-var total-token-supply uint u0)

;; ============================================================
;; Data Maps
;; ============================================================

;; Whitelisted emissions oracles
(define-map oracles principal bool)

;; Governance token balances (members / stakeholders)
(define-map member-tokens principal uint)

;; Emissions data submitted by oracles
;;   emission-id -> record
(define-map emissions-data uint {
    oracle:      principal,
    region:      (string-ascii 64),
    co2-tonnes:  uint,           ;; metric tonnes CO2-equivalent * 100 (2 decimal precision)
    period-start: uint,          ;; block height
    period-end:   uint,          ;; block height
    submitted-at: uint           ;; block height of submission
})

;; Climate policy proposals
;;   policy-id -> record
(define-map policies uint {
    proposer:        principal,
    title:           (string-ascii 128),
    description:     (string-ascii 512),
    target-emission-id: uint,    ;; the emission reading this policy addresses
    reduction-target: uint,      ;; target reduction in CO2 tonnes * 100
    yes-votes:       uint,
    no-votes:        uint,
    abstain-votes:   uint,
    start-block:     uint,
    end-block:       uint,
    outcome:         uint,       ;; OUTCOME-PENDING | OUTCOME-PASSED | OUTCOME-FAILED
    finalized:       bool
})

;; Vote records - prevents double-voting
;;   (policy-id, voter) -> vote-cast (u1=yes, u2=no, u3=abstain)
(define-map votes {policy-id: uint, voter: principal} uint)

;; ============================================================
;; Private Helpers
;; ============================================================

(define-private (is-owner)
    (is-eq tx-sender CONTRACT-OWNER))

(define-private (is-oracle (who principal))
    (default-to false (map-get? oracles who)))

(define-private (policy-exists (pid uint))
    (is-some (map-get? policies pid)))

(define-private (policy-is-open (pid uint))
    (match (map-get? policies pid)
        policy (and
                    (is-eq (get outcome policy) OUTCOME-PENDING)
                    (not (get finalized policy))
                    (<= stacks-block-height (get end-block policy)))
        false))

;; Calculate whether a proposal has met quorum.
;; quorum = (yes + no + abstain) * 100 / total-supply >= quorum-threshold
(define-private (has-quorum (yes uint) (no uint) (abstain uint))
    (let (
        (total-cast (+ yes (+ no abstain)))
        (supply     (var-get total-token-supply))
    )
    (if (is-eq supply u0)
        false
        (>= (* total-cast u100) (* supply (var-get quorum-threshold))))))

;; ============================================================
;; Oracle Management (owner only)
;; ============================================================

(define-public (add-oracle (oracle principal))
    (begin
        (asserts! (is-owner) ERR-NOT-OWNER)
        (asserts! (not (is-oracle oracle)) ERR-ORACLE-EXISTS)
        (map-set oracles oracle true)
        (ok true)))

(define-public (remove-oracle (oracle principal))
    (begin
        (asserts! (is-owner) ERR-NOT-OWNER)
        (asserts! (is-oracle oracle) ERR-ORACLE-NOT-FOUND)
        (map-delete oracles oracle)
        (ok true)))

;; ============================================================
;; Member / Token Management (owner only)
;; ============================================================

;; Register a new governance member and mint their initial token allocation
(define-public (add-member (member principal) (tokens uint))
    (begin
        (asserts! (is-owner) ERR-NOT-OWNER)
        (asserts! (> tokens u0) ERR-ZERO-WEIGHT)
        (asserts! (is-none (map-get? member-tokens member)) ERR-MEMBER-EXISTS)
        (map-set member-tokens member tokens)
        (var-set total-token-supply (+ (var-get total-token-supply) tokens))
        (ok true)))

;; Adjust a member's token balance (owner-controlled delegation / slashing)
(define-public (set-member-tokens (member principal) (tokens uint))
    (begin
        (asserts! (is-owner) ERR-NOT-OWNER)
        (let ((old-balance (default-to u0 (map-get? member-tokens member))))
            (var-set total-token-supply
                (+ (- (var-get total-token-supply) old-balance) tokens))
            (if (> tokens u0)
                (map-set member-tokens member tokens)
                (map-delete member-tokens member))
            (ok true))))

;; ============================================================
;; Governance Parameter Updates (owner only)
;; ============================================================

(define-public (set-quorum-threshold (new-threshold uint))
    (begin
        (asserts! (is-owner) ERR-NOT-OWNER)
        (asserts! (and (> new-threshold u0) (<= new-threshold u100)) ERR-INVALID-THRESHOLD)
        (var-set quorum-threshold new-threshold)
        (ok true)))

(define-public (set-voting-period (new-period uint))
    (begin
        (asserts! (is-owner) ERR-NOT-OWNER)
        (asserts! (> new-period u0) ERR-INVALID-PERIOD)
        (var-set voting-period new-period)
        (ok true)))

;; ============================================================
;; Emissions Data Submission (oracle only)
;; ============================================================

(define-public (submit-emission
    (region      (string-ascii 64))
    (co2-tonnes  uint)
    (period-start uint)
    (period-end   uint))
    (begin
        (asserts! (is-oracle tx-sender) ERR-NOT-ORACLE)
        (asserts! (< period-start period-end) ERR-INVALID-PERIOD)
        (let ((eid (var-get next-emission-id)))
            (map-set emissions-data eid {
                oracle:       tx-sender,
                region:       region,
                co2-tonnes:   co2-tonnes,
                period-start: period-start,
                period-end:   period-end,
                submitted-at: stacks-block-height
            })
            (var-set next-emission-id (+ eid u1))
            (ok eid))))

;; ============================================================
;; Policy Proposal Creation (members only)
;; ============================================================

(define-public (create-policy
    (title              (string-ascii 128))
    (description        (string-ascii 512))
    (target-emission-id uint)
    (reduction-target   uint))
    (begin
        (asserts! (is-some (map-get? member-tokens tx-sender)) ERR-NOT-MEMBER)
        (asserts! (is-some (map-get? emissions-data target-emission-id)) ERR-POLICY-NOT-FOUND)
        (asserts! (> reduction-target u0) ERR-ZERO-WEIGHT)
        (let (
            (pid   (var-get next-policy-id))
            (start stacks-block-height)
            (end-b (+ stacks-block-height (var-get voting-period)))
        )
        (map-set policies pid {
            proposer:           tx-sender,
            title:              title,
            description:        description,
            target-emission-id: target-emission-id,
            reduction-target:   reduction-target,
            yes-votes:          u0,
            no-votes:           u0,
            abstain-votes:      u0,
            start-block:        start,
            end-block:          end-b,
            outcome:            OUTCOME-PENDING,
            finalized:          false
        })
        (var-set next-policy-id (+ pid u1))
        (ok pid))))

;; ============================================================
;; Voting (members only)
;; ============================================================

;; vote-type: u1 = yes, u2 = no, u3 = abstain
(define-public (cast-vote (policy-id uint) (vote-type uint))
    (begin
        (asserts! (policy-exists policy-id)  ERR-POLICY-NOT-FOUND)
        (asserts! (policy-is-open policy-id) ERR-POLICY-CLOSED)
        (let ((weight (default-to u0 (map-get? member-tokens tx-sender))))
            (asserts! (> weight u0) ERR-INSUFFICIENT-TOKENS)
            (asserts! (is-none (map-get? votes {policy-id: policy-id, voter: tx-sender}))
                      ERR-ALREADY-VOTED)
            (asserts! (and (>= vote-type u1) (<= vote-type u3)) ERR-ZERO-WEIGHT)
            (let ((policy (unwrap-panic (map-get? policies policy-id))))
                (map-set votes {policy-id: policy-id, voter: tx-sender} vote-type)
                (if (is-eq vote-type u1)
                    ;; yes
                    (map-set policies policy-id
                        (merge policy {yes-votes: (+ (get yes-votes policy) weight)}))
                    (if (is-eq vote-type u2)
                        ;; no
                        (map-set policies policy-id
                            (merge policy {no-votes: (+ (get no-votes policy) weight)}))
                        ;; abstain
                        (map-set policies policy-id
                            (merge policy {abstain-votes: (+ (get abstain-votes policy) weight)}))))
                (ok true)))))

;; ============================================================
;; Policy Finalization (anyone may call after voting period ends)
;; ============================================================

(define-public (finalize-policy (policy-id uint))
    (begin
        (asserts! (policy-exists policy-id)           ERR-POLICY-NOT-FOUND)
        (let ((policy (unwrap-panic (map-get? policies policy-id))))
            (asserts! (not (get finalized policy))    ERR-ALREADY-FINALIZED)
            (asserts! (> stacks-block-height (get end-block policy)) ERR-NOT-EXPIRED)
            (let (
                (yes     (get yes-votes policy))
                (no      (get no-votes policy))
                (abstain (get abstain-votes policy))
                (quorum-met (has-quorum yes no abstain))
                ;; Majority: yes strictly more than no (abstentions neutral)
                (majority   (> yes no))
                (outcome    (if (and quorum-met majority) OUTCOME-PASSED OUTCOME-FAILED))
            )
            (map-set policies policy-id
                (merge policy {outcome: outcome, finalized: true}))
            (ok outcome)))))

;; ============================================================
;; Read-Only Functions
;; ============================================================

(define-read-only (get-policy (policy-id uint))
    (map-get? policies policy-id))

(define-read-only (get-emission (emission-id uint))
    (map-get? emissions-data emission-id))

(define-read-only (get-member-tokens (member principal))
    (default-to u0 (map-get? member-tokens member)))

(define-read-only (get-vote (policy-id uint) (voter principal))
    (map-get? votes {policy-id: policy-id, voter: voter}))

(define-read-only (get-total-supply)
    (var-get total-token-supply))

(define-read-only (get-quorum-threshold)
    (var-get quorum-threshold))

(define-read-only (get-voting-period)
    (var-get voting-period))

(define-read-only (get-next-policy-id)
    (var-get next-policy-id))

(define-read-only (get-next-emission-id)
    (var-get next-emission-id))

(define-read-only (is-oracle-registered (who principal))
    (is-oracle who))

(define-read-only (policy-status (policy-id uint))
    (match (map-get? policies policy-id)
        policy (if (get finalized policy)
                    (get outcome policy)
                    (if (policy-is-open policy-id)
                        OUTCOME-PENDING
                        OUTCOME-PENDING))  ;; expired but not yet finalized
        OUTCOME-PENDING))
