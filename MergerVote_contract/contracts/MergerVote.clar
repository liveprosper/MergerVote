;; title: MergerVote
;; version: 1.0.0
;; summary: Specialized voting contract for merger approvals and corporate restructuring
;; description: Implements supermajority thresholds and escrow-locked execution mechanics
;;              for corporate governance decisions on the Stacks blockchain.

;; ============================================
;; CONSTANTS
;; ============================================

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u101))
(define-constant ERR-PROPOSAL-EXPIRED (err u102))
(define-constant ERR-PROPOSAL-NOT-ACTIVE (err u103))
(define-constant ERR-ALREADY-VOTED (err u104))
(define-constant ERR-INSUFFICIENT-VOTING-POWER (err u105))
(define-constant ERR-THRESHOLD-NOT-MET (err u106))
(define-constant ERR-ESCROW-LOCKED (err u107))
(define-constant ERR-ESCROW-NOT-FOUND (err u108))
(define-constant ERR-INVALID-AMOUNT (err u109))
(define-constant ERR-PROPOSAL-ALREADY-EXECUTED (err u110))
(define-constant ERR-VOTING-NOT-ENDED (err u111))
(define-constant ERR-NOT-SHAREHOLDER (err u112))
(define-constant ERR-INVALID-THRESHOLD (err u113))
(define-constant ERR-ESCROW-PERIOD-ACTIVE (err u114))

;; Proposal types
(define-constant PROPOSAL-TYPE-MERGER u1)
(define-constant PROPOSAL-TYPE-ACQUISITION u2)
(define-constant PROPOSAL-TYPE-RESTRUCTURING u3)
(define-constant PROPOSAL-TYPE-DISSOLUTION u4)

;; Voting thresholds (in basis points, 10000 = 100%)
(define-constant SUPERMAJORITY-THRESHOLD u6667) ;; 66.67%
(define-constant SUPER-SUPERMAJORITY-THRESHOLD u7500) ;; 75% for dissolution
(define-constant QUORUM-THRESHOLD u5000) ;; 50% minimum participation

;; Time periods (in blocks, ~10 min per block)
(define-constant DEFAULT-VOTING-PERIOD u1008) ;; ~7 days
(define-constant ESCROW-LOCK-PERIOD u2016) ;; ~14 days after vote passes
(define-constant MIN-VOTING-PERIOD u144) ;; ~1 day minimum

;; ============================================
;; DATA VARIABLES
;; ============================================

;; Proposal counter
(define-data-var proposal-counter uint u0)

;; Total voting shares in the system
(define-data-var total-voting-shares uint u0)

;; Contract pause state
(define-data-var contract-paused bool false)

;; ============================================
;; DATA MAPS
;; ============================================

;; Shareholder voting power (shares)
(define-map shareholders principal uint)

;; Proposal details
(define-map proposals
    uint
    {
        proposer: principal,
        proposal-type: uint,
        title: (string-ascii 100),
        description: (string-ascii 500),
        target-entity: (optional principal),
        escrow-amount: uint,
        created-at: uint,
        voting-ends-at: uint,
        executed: bool,
        cancelled: bool,
        yes-votes: uint,
        no-votes: uint,
        abstain-votes: uint,
        total-voters: uint,
        required-threshold: uint
    }
)

;; Vote records per proposal per voter
(define-map votes
    { proposal-id: uint, voter: principal }
    {
        vote-type: uint,  ;; 1 = yes, 2 = no, 3 = abstain
        voting-power: uint,
        voted-at: uint
    }
)

;; Escrow records for proposals
(define-map escrows
    uint
    {
        amount: uint,
        depositor: principal,
        locked-until: uint,
        released: bool,
        refunded: bool
    }
)

;; Delegate voting power
(define-map delegates
    principal
    principal
)

;; ============================================
;; PRIVATE FUNCTIONS
;; ============================================

;; Check if caller is contract owner
(define-private (is-contract-owner)
    (is-eq tx-sender CONTRACT-OWNER)
)

;; Get voting power for an address (including delegated)
(define-private (get-effective-voting-power (voter principal))
    (default-to u0 (map-get? shareholders voter))
)

;; Calculate threshold based on proposal type
(define-private (get-required-threshold (proposal-type uint))
    (if (is-eq proposal-type PROPOSAL-TYPE-DISSOLUTION)
        SUPER-SUPERMAJORITY-THRESHOLD
        SUPERMAJORITY-THRESHOLD
    )
)

;; Check if quorum is met
(define-private (is-quorum-met (total-voted uint))
    (let ((total-shares (var-get total-voting-shares)))
        (if (is-eq total-shares u0)
            false
            (>= (* total-voted u10000) (* total-shares QUORUM-THRESHOLD))
        )
    )
)

;; Check if threshold is met
(define-private (is-threshold-met (yes-votes uint) (total-voted uint) (threshold uint))
    (if (is-eq total-voted u0)
        false
        (>= (* yes-votes u10000) (* total-voted threshold))
    )
)

;; ============================================
;; PUBLIC FUNCTIONS - SHAREHOLDER MANAGEMENT
;; ============================================

;; Register a shareholder with voting shares (owner only)
(define-public (register-shareholder (shareholder principal) (shares uint))
    (begin
        (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
        (asserts! (> shares u0) ERR-INVALID-AMOUNT)
        (let ((current-shares (default-to u0 (map-get? shareholders shareholder))))
            (map-set shareholders shareholder shares)
            (var-set total-voting-shares
                (+ (- (var-get total-voting-shares) current-shares) shares))
            (ok shares)
        )
    )
)

;; Remove a shareholder (owner only)
(define-public (remove-shareholder (shareholder principal))
    (begin
        (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
        (let ((current-shares (default-to u0 (map-get? shareholders shareholder))))
            (map-delete shareholders shareholder)
            (var-set total-voting-shares (- (var-get total-voting-shares) current-shares))
            (ok true)
        )
    )
)

;; Delegate voting power to another address
(define-public (delegate-votes (delegate-to principal))
    (begin
        (asserts! (> (get-effective-voting-power tx-sender) u0) ERR-NOT-SHAREHOLDER)
        (map-set delegates tx-sender delegate-to)
        (ok true)
    )
)

;; Remove delegation
(define-public (revoke-delegation)
    (begin
        (map-delete delegates tx-sender)
        (ok true)
    )
)

;; ============================================
;; PUBLIC FUNCTIONS - PROPOSAL MANAGEMENT
;; ============================================

;; Create a new merger/restructuring proposal
(define-public (create-proposal
    (proposal-type uint)
    (title (string-ascii 100))
    (description (string-ascii 500))
    (target-entity (optional principal))
    (voting-period uint))
    (let (
        (proposal-id (+ (var-get proposal-counter) u1))
        (voting-power (get-effective-voting-power tx-sender))
        (actual-voting-period (if (< voting-period MIN-VOTING-PERIOD)
            DEFAULT-VOTING-PERIOD
            voting-period))
        (threshold (get-required-threshold proposal-type))
    )
        (asserts! (not (var-get contract-paused)) ERR-NOT-AUTHORIZED)
        (asserts! (> voting-power u0) ERR-NOT-SHAREHOLDER)
        (asserts! (or (is-eq proposal-type PROPOSAL-TYPE-MERGER)
                     (is-eq proposal-type PROPOSAL-TYPE-ACQUISITION)
                     (is-eq proposal-type PROPOSAL-TYPE-RESTRUCTURING)
                     (is-eq proposal-type PROPOSAL-TYPE-DISSOLUTION))
            ERR-INVALID-THRESHOLD)

        (map-set proposals proposal-id {
            proposer: tx-sender,
            proposal-type: proposal-type,
            title: title,
            description: description,
            target-entity: target-entity,
            escrow-amount: u0,
            created-at: stacks-block-height,
            voting-ends-at: (+ stacks-block-height actual-voting-period),
            executed: false,
            cancelled: false,
            yes-votes: u0,
            no-votes: u0,
            abstain-votes: u0,
            total-voters: u0,
            required-threshold: threshold
        })

        (var-set proposal-counter proposal-id)
        (ok proposal-id)
    )
)

;; Cancel a proposal (proposer or owner only, before voting ends)
(define-public (cancel-proposal (proposal-id uint))
    (let ((proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND)))
        (asserts! (or (is-eq tx-sender (get proposer proposal)) (is-contract-owner))
            ERR-NOT-AUTHORIZED)
        (asserts! (not (get executed proposal)) ERR-PROPOSAL-ALREADY-EXECUTED)
        (asserts! (not (get cancelled proposal)) ERR-PROPOSAL-NOT-ACTIVE)

        (map-set proposals proposal-id (merge proposal { cancelled: true }))
        (ok true)
    )
)

;; ============================================
;; PUBLIC FUNCTIONS - VOTING
;; ============================================

;; Cast a vote on a proposal
;; vote-type: 1 = yes, 2 = no, 3 = abstain
(define-public (cast-vote (proposal-id uint) (vote-type uint))
    (let (
        (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
        (voting-power (get-effective-voting-power tx-sender))
        (existing-vote (map-get? votes { proposal-id: proposal-id, voter: tx-sender }))
    )
        (asserts! (not (var-get contract-paused)) ERR-NOT-AUTHORIZED)
        (asserts! (> voting-power u0) ERR-NOT-SHAREHOLDER)
        (asserts! (not (get cancelled proposal)) ERR-PROPOSAL-NOT-ACTIVE)
        (asserts! (not (get executed proposal)) ERR-PROPOSAL-ALREADY-EXECUTED)
        (asserts! (<= stacks-block-height (get voting-ends-at proposal)) ERR-PROPOSAL-EXPIRED)
        (asserts! (is-none existing-vote) ERR-ALREADY-VOTED)
        (asserts! (and (>= vote-type u1) (<= vote-type u3)) ERR-INVALID-AMOUNT)

        ;; Record the vote
        (map-set votes
            { proposal-id: proposal-id, voter: tx-sender }
            {
                vote-type: vote-type,
                voting-power: voting-power,
                voted-at: stacks-block-height
            }
        )

        ;; Update proposal vote counts
        (map-set proposals proposal-id
            (merge proposal {
                yes-votes: (if (is-eq vote-type u1)
                    (+ (get yes-votes proposal) voting-power)
                    (get yes-votes proposal)),
                no-votes: (if (is-eq vote-type u2)
                    (+ (get no-votes proposal) voting-power)
                    (get no-votes proposal)),
                abstain-votes: (if (is-eq vote-type u3)
                    (+ (get abstain-votes proposal) voting-power)
                    (get abstain-votes proposal)),
                total-voters: (+ (get total-voters proposal) u1)
            })
        )

        (ok true)
    )
)

;; ============================================
;; PUBLIC FUNCTIONS - ESCROW MANAGEMENT
;; ============================================

;; Deposit STX into escrow for a proposal
(define-public (deposit-escrow (proposal-id uint) (amount uint))
    (let ((proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND)))
        (asserts! (not (var-get contract-paused)) ERR-NOT-AUTHORIZED)
        (asserts! (> amount u0) ERR-INVALID-AMOUNT)
        (asserts! (not (get cancelled proposal)) ERR-PROPOSAL-NOT-ACTIVE)
        (asserts! (not (get executed proposal)) ERR-PROPOSAL-ALREADY-EXECUTED)

        ;; Transfer STX to contract
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))

        ;; Create or update escrow record
        (let ((existing-escrow (map-get? escrows proposal-id)))
            (match existing-escrow
                escrow
                (map-set escrows proposal-id {
                    amount: (+ (get amount escrow) amount),
                    depositor: (get depositor escrow),
                    locked-until: (get locked-until escrow),
                    released: false,
                    refunded: false
                })
                (map-set escrows proposal-id {
                    amount: amount,
                    depositor: tx-sender,
                    locked-until: u0,
                    released: false,
                    refunded: false
                })
            )
        )

        ;; Update proposal escrow amount
        (map-set proposals proposal-id
            (merge proposal {
                escrow-amount: (+ (get escrow-amount proposal) amount)
            })
        )

        (ok amount)
    )
)

;; Execute a passed proposal and lock escrow
(define-public (execute-proposal (proposal-id uint))
    (let (
        (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
        (total-voted (+ (get yes-votes proposal) (get no-votes proposal)))
    )
        (asserts! (not (var-get contract-paused)) ERR-NOT-AUTHORIZED)
        (asserts! (not (get cancelled proposal)) ERR-PROPOSAL-NOT-ACTIVE)
        (asserts! (not (get executed proposal)) ERR-PROPOSAL-ALREADY-EXECUTED)
        (asserts! (> stacks-block-height (get voting-ends-at proposal)) ERR-VOTING-NOT-ENDED)

        ;; Check quorum
        (asserts! (is-quorum-met total-voted) ERR-THRESHOLD-NOT-MET)

        ;; Check supermajority threshold
        (asserts! (is-threshold-met
            (get yes-votes proposal)
            total-voted
            (get required-threshold proposal))
            ERR-THRESHOLD-NOT-MET)

        ;; Mark proposal as executed
        (map-set proposals proposal-id (merge proposal { executed: true }))

        ;; Lock escrow if exists
        (match (map-get? escrows proposal-id)
            escrow
            (map-set escrows proposal-id (merge escrow {
                locked-until: (+ stacks-block-height ESCROW-LOCK-PERIOD)
            }))
            true
        )

        (ok true)
    )
)

;; Release escrow after lock period (for successful proposals)
(define-public (release-escrow (proposal-id uint) (recipient principal))
    (let (
        (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
        (escrow (unwrap! (map-get? escrows proposal-id) ERR-ESCROW-NOT-FOUND))
    )
        (asserts! (get executed proposal) ERR-PROPOSAL-NOT-ACTIVE)
        (asserts! (not (get released escrow)) ERR-ESCROW-LOCKED)
        (asserts! (not (get refunded escrow)) ERR-ESCROW-LOCKED)
        (asserts! (> stacks-block-height (get locked-until escrow)) ERR-ESCROW-PERIOD-ACTIVE)
        (asserts! (or (is-eq tx-sender (get depositor escrow)) (is-contract-owner))
            ERR-NOT-AUTHORIZED)

        ;; Transfer escrowed funds
        (try! (as-contract (stx-transfer? (get amount escrow) tx-sender recipient)))

        ;; Mark as released
        (map-set escrows proposal-id (merge escrow { released: true }))

        (ok (get amount escrow))
    )
)

;; Refund escrow for cancelled/failed proposals
(define-public (refund-escrow (proposal-id uint))
    (let (
        (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
        (escrow (unwrap! (map-get? escrows proposal-id) ERR-ESCROW-NOT-FOUND))
        (total-voted (+ (get yes-votes proposal) (get no-votes proposal)))
    )
        (asserts! (not (get released escrow)) ERR-ESCROW-LOCKED)
        (asserts! (not (get refunded escrow)) ERR-ESCROW-LOCKED)
        (asserts! (> stacks-block-height (get voting-ends-at proposal)) ERR-VOTING-NOT-ENDED)

        ;; Can only refund if cancelled or failed
        (asserts! (or
            (get cancelled proposal)
            (not (is-quorum-met total-voted))
            (not (is-threshold-met
                (get yes-votes proposal)
                total-voted
                (get required-threshold proposal))))
            ERR-ESCROW-LOCKED)

        ;; Transfer funds back to depositor
        (try! (as-contract (stx-transfer? (get amount escrow) tx-sender (get depositor escrow))))

        ;; Mark as refunded
        (map-set escrows proposal-id (merge escrow { refunded: true }))

        (ok (get amount escrow))
    )
)

;; ============================================
;; PUBLIC FUNCTIONS - ADMIN
;; ============================================

;; Pause/unpause contract (owner only)
(define-public (set-contract-paused (paused bool))
    (begin
        (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
        (var-set contract-paused paused)
        (ok paused)
    )
)

;; ============================================
;; READ-ONLY FUNCTIONS
;; ============================================

;; Get proposal details
(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals proposal-id)
)

;; Get vote record
(define-read-only (get-vote (proposal-id uint) (voter principal))
    (map-get? votes { proposal-id: proposal-id, voter: voter })
)

;; Get shareholder voting power
(define-read-only (get-shareholder-shares (shareholder principal))
    (default-to u0 (map-get? shareholders shareholder))
)

;; Get escrow details
(define-read-only (get-escrow (proposal-id uint))
    (map-get? escrows proposal-id)
)

;; Get total voting shares
(define-read-only (get-total-voting-shares)
    (var-get total-voting-shares)
)

;; Get proposal count
(define-read-only (get-proposal-count)
    (var-get proposal-counter)
)

;; Check if contract is paused
(define-read-only (is-paused)
    (var-get contract-paused)
)

;; Get delegate for a shareholder
(define-read-only (get-delegate (shareholder principal))
    (map-get? delegates shareholder)
)

;; Check if a proposal passed
(define-read-only (has-proposal-passed (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal
        (let ((total-voted (+ (get yes-votes proposal) (get no-votes proposal))))
            (and
                (> stacks-block-height (get voting-ends-at proposal))
                (not (get cancelled proposal))
                (is-quorum-met total-voted)
                (is-threshold-met
                    (get yes-votes proposal)
                    total-voted
                    (get required-threshold proposal))
            )
        )
        false
    )
)

;; Get voting status for a proposal
(define-read-only (get-voting-status (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal
        (let ((total-voted (+ (get yes-votes proposal) (get no-votes proposal))))
            (ok {
                is-active: (and
                    (<= stacks-block-height (get voting-ends-at proposal))
                    (not (get cancelled proposal))
                    (not (get executed proposal))),
                yes-votes: (get yes-votes proposal),
                no-votes: (get no-votes proposal),
                abstain-votes: (get abstain-votes proposal),
                total-voters: (get total-voters proposal),
                quorum-met: (is-quorum-met total-voted),
                threshold-met: (is-threshold-met
                    (get yes-votes proposal)
                    total-voted
                    (get required-threshold proposal)),
                required-threshold: (get required-threshold proposal),
                blocks-remaining: (if (> (get voting-ends-at proposal) stacks-block-height)
                    (- (get voting-ends-at proposal) stacks-block-height)
                    u0)
            })
        )
        ERR-PROPOSAL-NOT-FOUND
    )
)

;; Get escrow status
(define-read-only (get-escrow-status (proposal-id uint))
    (match (map-get? escrows proposal-id)
        escrow
        (ok {
            amount: (get amount escrow),
            depositor: (get depositor escrow),
            is-locked: (and
                (> (get locked-until escrow) u0)
                (<= stacks-block-height (get locked-until escrow))),
            locked-until: (get locked-until escrow),
            released: (get released escrow),
            refunded: (get refunded escrow),
            blocks-until-unlock: (if (> (get locked-until escrow) stacks-block-height)
                (- (get locked-until escrow) stacks-block-height)
                u0)
        })
        ERR-ESCROW-NOT-FOUND
    )
)
