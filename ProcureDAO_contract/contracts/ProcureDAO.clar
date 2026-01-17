;; title: ProcureDAO
;; version: 1.0.0
;; summary: Procurement governance contract for supplier evaluation and contract award decisions
;; description: Features transparent bidding, reputation scoring, and multi-sig approval for procurement decisions

;; =============================================
;; CONSTANTS
;; =============================================

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-PROCUREMENT-NOT-FOUND (err u101))
(define-constant ERR-PROCUREMENT-NOT-OPEN (err u102))
(define-constant ERR-BID-NOT-FOUND (err u103))
(define-constant ERR-SUPPLIER-NOT-FOUND (err u104))
(define-constant ERR-ALREADY-SIGNED (err u105))
(define-constant ERR-NOT-SIGNER (err u106))
(define-constant ERR-INSUFFICIENT-SIGNATURES (err u107))
(define-constant ERR-INVALID-STATUS (err u108))
(define-constant ERR-BID-ALREADY-EXISTS (err u109))
(define-constant ERR-INVALID-AMOUNT (err u110))
(define-constant ERR-INVALID-RATING (err u111))
(define-constant ERR-ALREADY-REGISTERED (err u112))
(define-constant ERR-AWARD-NOT-FOUND (err u113))
(define-constant ERR-NOT-AWARDED (err u114))
(define-constant ERR-ALREADY-COMPLETED (err u115))

;; Procurement status
(define-constant STATUS-OPEN u1)
(define-constant STATUS-EVALUATION u2)
(define-constant STATUS-AWARDED u3)
(define-constant STATUS-COMPLETED u4)
(define-constant STATUS-CANCELLED u5)

;; Signature threshold for multi-sig approval (minimum 2 out of 3 signers)
(define-constant SIGNATURE-THRESHOLD u2)

;; Maximum rating score
(define-constant MAX-RATING u100)

;; =============================================
;; DATA VARIABLES
;; =============================================

;; Contract owner
(define-data-var contract-owner principal tx-sender)

;; Counter for procurement IDs
(define-data-var procurement-counter uint u0)

;; Counter for bid IDs
(define-data-var bid-counter uint u0)

;; =============================================
;; DATA MAPS
;; =============================================

;; Multi-sig signers (authorized approvers)
(define-map signers principal bool)

;; Signer count
(define-data-var signer-count uint u0)

;; Procurement requests
(define-map procurements uint {
    creator: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    budget: uint,
    deadline: uint,
    status: uint,
    winning-bid-id: (optional uint),
    created-at: uint
})

;; Bids submitted by suppliers
(define-map bids uint {
    procurement-id: uint,
    supplier: principal,
    amount: uint,
    proposal: (string-ascii 500),
    submitted-at: uint
})

;; Mapping from (procurement-id, supplier) to bid-id to prevent duplicate bids
(define-map procurement-supplier-bids {procurement-id: uint, supplier: principal} uint)

;; Supplier profiles with reputation
(define-map suppliers principal {
    name: (string-ascii 100),
    total-contracts: uint,
    completed-contracts: uint,
    total-rating-points: uint,
    rating-count: uint,
    registered-at: uint
})

;; Contract award tracking
(define-map awards uint {
    procurement-id: uint,
    bid-id: uint,
    supplier: principal,
    amount: uint,
    signatures: (list 10 principal),
    approved: bool,
    created-at: uint
})

;; Award counter
(define-data-var award-counter uint u0)

;; =============================================
;; AUTHORIZATION FUNCTIONS
;; =============================================

;; Check if caller is contract owner
(define-private (is-owner)
    (is-eq tx-sender (var-get contract-owner))
)

;; Check if caller is an authorized signer
(define-private (is-signer (account principal))
    (default-to false (map-get? signers account))
)

;; =============================================
;; ADMIN FUNCTIONS
;; =============================================

;; Add a signer to the multi-sig
(define-public (add-signer (signer principal))
    (begin
        (asserts! (is-owner) ERR-NOT-AUTHORIZED)
        (asserts! (not (is-signer signer)) ERR-ALREADY-SIGNED)
        (map-set signers signer true)
        (var-set signer-count (+ (var-get signer-count) u1))
        (ok true)
    )
)

;; Remove a signer from the multi-sig
(define-public (remove-signer (signer principal))
    (begin
        (asserts! (is-owner) ERR-NOT-AUTHORIZED)
        (asserts! (is-signer signer) ERR-NOT-SIGNER)
        (map-delete signers signer)
        (var-set signer-count (- (var-get signer-count) u1))
        (ok true)
    )
)

;; Transfer ownership
(define-public (transfer-ownership (new-owner principal))
    (begin
        (asserts! (is-owner) ERR-NOT-AUTHORIZED)
        (var-set contract-owner new-owner)
        (ok true)
    )
)

;; =============================================
;; SUPPLIER FUNCTIONS
;; =============================================

;; Register as a supplier
(define-public (register-supplier (name (string-ascii 100)))
    (begin
        (asserts! (is-none (map-get? suppliers tx-sender)) ERR-ALREADY-REGISTERED)
        (map-set suppliers tx-sender {
            name: name,
            total-contracts: u0,
            completed-contracts: u0,
            total-rating-points: u0,
            rating-count: u0,
            registered-at: stacks-block-height
        })
        (ok true)
    )
)

;; =============================================
;; PROCUREMENT FUNCTIONS
;; =============================================

;; Create a new procurement request
(define-public (create-procurement
    (title (string-ascii 100))
    (description (string-ascii 500))
    (budget uint)
    (deadline uint))
    (let
        (
            (procurement-id (+ (var-get procurement-counter) u1))
        )
        (asserts! (> budget u0) ERR-INVALID-AMOUNT)
        (asserts! (> deadline stacks-block-height) ERR-INVALID-AMOUNT)
        (map-set procurements procurement-id {
            creator: tx-sender,
            title: title,
            description: description,
            budget: budget,
            deadline: deadline,
            status: STATUS-OPEN,
            winning-bid-id: none,
            created-at: stacks-block-height
        })
        (var-set procurement-counter procurement-id)
        (ok procurement-id)
    )
)

;; Move procurement to evaluation phase
(define-public (start-evaluation (procurement-id uint))
    (let
        (
            (procurement (unwrap! (map-get? procurements procurement-id) ERR-PROCUREMENT-NOT-FOUND))
        )
        (asserts! (is-eq (get creator procurement) tx-sender) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status procurement) STATUS-OPEN) ERR-PROCUREMENT-NOT-OPEN)
        (map-set procurements procurement-id (merge procurement {status: STATUS-EVALUATION}))
        (ok true)
    )
)

;; Cancel a procurement (only by creator while still open)
(define-public (cancel-procurement (procurement-id uint))
    (let
        (
            (procurement (unwrap! (map-get? procurements procurement-id) ERR-PROCUREMENT-NOT-FOUND))
        )
        (asserts! (is-eq (get creator procurement) tx-sender) ERR-NOT-AUTHORIZED)
        (asserts! (or (is-eq (get status procurement) STATUS-OPEN)
                      (is-eq (get status procurement) STATUS-EVALUATION)) ERR-INVALID-STATUS)
        (map-set procurements procurement-id (merge procurement {status: STATUS-CANCELLED}))
        (ok true)
    )
)

;; =============================================
;; BIDDING FUNCTIONS
;; =============================================

;; Submit a bid for a procurement
(define-public (submit-bid
    (procurement-id uint)
    (amount uint)
    (proposal (string-ascii 500)))
    (let
        (
            (procurement (unwrap! (map-get? procurements procurement-id) ERR-PROCUREMENT-NOT-FOUND))
            (bid-id (+ (var-get bid-counter) u1))
        )
        ;; Check supplier is registered
        (asserts! (is-some (map-get? suppliers tx-sender)) ERR-SUPPLIER-NOT-FOUND)
        ;; Check procurement is open for bidding
        (asserts! (is-eq (get status procurement) STATUS-OPEN) ERR-PROCUREMENT-NOT-OPEN)
        ;; Check bid amount is valid
        (asserts! (> amount u0) ERR-INVALID-AMOUNT)
        ;; Check supplier hasn't already bid on this procurement
        (asserts! (is-none (map-get? procurement-supplier-bids {procurement-id: procurement-id, supplier: tx-sender})) ERR-BID-ALREADY-EXISTS)

        ;; Create the bid
        (map-set bids bid-id {
            procurement-id: procurement-id,
            supplier: tx-sender,
            amount: amount,
            proposal: proposal,
            submitted-at: stacks-block-height
        })
        ;; Track that this supplier has bid on this procurement
        (map-set procurement-supplier-bids {procurement-id: procurement-id, supplier: tx-sender} bid-id)
        (var-set bid-counter bid-id)
        (ok bid-id)
    )
)

;; =============================================
;; AWARD FUNCTIONS (Multi-sig)
;; =============================================

;; Propose awarding a contract to a bid (initiates multi-sig process)
(define-public (propose-award (procurement-id uint) (bid-id uint))
    (let
        (
            (procurement (unwrap! (map-get? procurements procurement-id) ERR-PROCUREMENT-NOT-FOUND))
            (bid (unwrap! (map-get? bids bid-id) ERR-BID-NOT-FOUND))
            (award-id (+ (var-get award-counter) u1))
        )
        ;; Only signers can propose awards
        (asserts! (is-signer tx-sender) ERR-NOT-SIGNER)
        ;; Procurement must be in evaluation phase
        (asserts! (is-eq (get status procurement) STATUS-EVALUATION) ERR-INVALID-STATUS)
        ;; Bid must be for this procurement
        (asserts! (is-eq (get procurement-id bid) procurement-id) ERR-BID-NOT-FOUND)

        ;; Create award proposal with first signature
        (map-set awards award-id {
            procurement-id: procurement-id,
            bid-id: bid-id,
            supplier: (get supplier bid),
            amount: (get amount bid),
            signatures: (list tx-sender),
            approved: false,
            created-at: stacks-block-height
        })
        (var-set award-counter award-id)
        (ok award-id)
    )
)

;; Helper function to check if principal is in list
(define-private (contains-principal (principals (list 10 principal)) (check principal))
    (is-some (index-of? principals check))
)

;; Sign an award proposal (multi-sig approval)
(define-public (sign-award (award-id uint))
    (let
        (
            (award (unwrap! (map-get? awards award-id) ERR-AWARD-NOT-FOUND))
            (current-signatures (get signatures award))
        )
        ;; Only signers can sign
        (asserts! (is-signer tx-sender) ERR-NOT-SIGNER)
        ;; Award must not be already approved
        (asserts! (not (get approved award)) ERR-ALREADY-SIGNED)
        ;; Signer must not have already signed
        (asserts! (not (contains-principal current-signatures tx-sender)) ERR-ALREADY-SIGNED)

        (let
            (
                (new-signatures (unwrap! (as-max-len? (append current-signatures tx-sender) u10) ERR-ALREADY-SIGNED))
                (new-sig-count (len new-signatures))
            )
            ;; Update award with new signature
            (if (>= new-sig-count SIGNATURE-THRESHOLD)
                ;; Threshold met - approve the award
                (begin
                    (map-set awards award-id (merge award {
                        signatures: new-signatures,
                        approved: true
                    }))
                    ;; Update procurement status
                    (match (map-get? procurements (get procurement-id award))
                        procurement
                        (begin
                            (map-set procurements (get procurement-id award)
                                (merge procurement {
                                    status: STATUS-AWARDED,
                                    winning-bid-id: (some (get bid-id award))
                                }))
                            ;; Update supplier's contract count
                            (match (map-get? suppliers (get supplier award))
                                supplier
                                (map-set suppliers (get supplier award)
                                    (merge supplier {
                                        total-contracts: (+ (get total-contracts supplier) u1)
                                    }))
                                false
                            )
                            (ok true)
                        )
                        (ok true)
                    )
                )
                ;; Threshold not met - just update signatures
                (begin
                    (map-set awards award-id (merge award {signatures: new-signatures}))
                    (ok true)
                )
            )
        )
    )
)

;; =============================================
;; COMPLETION AND RATING FUNCTIONS
;; =============================================

;; Mark a procurement as completed and rate the supplier
(define-public (complete-procurement (procurement-id uint) (rating uint))
    (let
        (
            (procurement (unwrap! (map-get? procurements procurement-id) ERR-PROCUREMENT-NOT-FOUND))
            (winning-bid-id (unwrap! (get winning-bid-id procurement) ERR-NOT-AWARDED))
            (bid (unwrap! (map-get? bids winning-bid-id) ERR-BID-NOT-FOUND))
        )
        ;; Only creator can complete
        (asserts! (is-eq (get creator procurement) tx-sender) ERR-NOT-AUTHORIZED)
        ;; Must be in awarded status
        (asserts! (is-eq (get status procurement) STATUS-AWARDED) ERR-INVALID-STATUS)
        ;; Rating must be valid (0-100)
        (asserts! (<= rating MAX-RATING) ERR-INVALID-RATING)

        ;; Update procurement status
        (map-set procurements procurement-id (merge procurement {status: STATUS-COMPLETED}))

        ;; Update supplier reputation
        (match (map-get? suppliers (get supplier bid))
            supplier
            (map-set suppliers (get supplier bid)
                (merge supplier {
                    completed-contracts: (+ (get completed-contracts supplier) u1),
                    total-rating-points: (+ (get total-rating-points supplier) rating),
                    rating-count: (+ (get rating-count supplier) u1)
                }))
            false
        )
        (ok true)
    )
)

;; =============================================
;; READ-ONLY FUNCTIONS
;; =============================================

;; Get procurement details
(define-read-only (get-procurement (procurement-id uint))
    (map-get? procurements procurement-id)
)

;; Get bid details
(define-read-only (get-bid (bid-id uint))
    (map-get? bids bid-id)
)

;; Get supplier details
(define-read-only (get-supplier (supplier principal))
    (map-get? suppliers supplier)
)

;; Get supplier reputation score (average rating)
(define-read-only (get-supplier-reputation (supplier principal))
    (match (map-get? suppliers supplier)
        supplier-data
        (if (> (get rating-count supplier-data) u0)
            (some (/ (get total-rating-points supplier-data) (get rating-count supplier-data)))
            (some u0)
        )
        none
    )
)

;; Get award details
(define-read-only (get-award (award-id uint))
    (map-get? awards award-id)
)

;; Check if an address is a signer
(define-read-only (check-is-signer (account principal))
    (is-signer account)
)

;; Get current procurement counter
(define-read-only (get-procurement-count)
    (var-get procurement-counter)
)

;; Get current bid counter
(define-read-only (get-bid-count)
    (var-get bid-counter)
)

;; Get current award counter
(define-read-only (get-award-count)
    (var-get award-counter)
)

;; Get signer count
(define-read-only (get-signer-count)
    (var-get signer-count)
)

;; Get contract owner
(define-read-only (get-contract-owner)
    (var-get contract-owner)
)

;; Get bid ID for a supplier on a specific procurement
(define-read-only (get-supplier-bid-for-procurement (procurement-id uint) (supplier principal))
    (map-get? procurement-supplier-bids {procurement-id: procurement-id, supplier: supplier})
)

;; Get signature threshold
(define-read-only (get-signature-threshold)
    SIGNATURE-THRESHOLD
)
