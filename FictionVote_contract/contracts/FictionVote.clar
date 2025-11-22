;; title: FictionVote
;; version: 1.0.0
;; summary: Interactive fiction voting platform for creative writing development
;; description: Enables reader participation in narrative choices and chapter prioritization
;; through token-weighted voting on story directions and chapter content

;; traits
;;

;; token definitions
;;

;; constants
;;
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-vote (err u104))
(define-constant err-voting-closed (err u105))
(define-constant err-insufficient-tokens (err u106))
(define-constant err-invalid-params (err u107))

;; data vars
;;
(define-data-var story-count uint u0)
(define-data-var chapter-count uint u0)
(define-data-var choice-count uint u0)

;; data maps
;;

;; Stories: Main fiction works
(define-map stories
    { story-id: uint }
    {
        author: principal,
        title: (string-ascii 100),
        description: (string-utf8 500),
        active: bool,
        total-chapters: uint,
        created-at: uint
    }
)

;; Chapters: Individual chapters within stories
(define-map chapters
    { chapter-id: uint }
    {
        story-id: uint,
        chapter-number: uint,
        title: (string-ascii 100),
        content-hash: (string-ascii 64), ;; IPFS hash or content identifier
        author: principal,
        vote-count: uint,
        total-weight: uint,
        published: bool,
        created-at: uint
    }
)

;; Narrative Choices: Voting options for story direction
(define-map narrative-choices
    { choice-id: uint }
    {
        story-id: uint,
        chapter-id: uint,
        description: (string-utf8 200),
        vote-count: uint,
        total-weight: uint,
        voting-open: bool,
        created-by: principal,
        created-at: uint,
        deadline: uint
    }
)

;; Reader voting power (token balance)
(define-map reader-tokens
    { reader: principal }
    { balance: uint }
)

;; Track votes on narrative choices
(define-map choice-votes
    { choice-id: uint, voter: principal }
    { weight: uint, voted-at: uint }
)

;; Track votes on chapters (for prioritization)
(define-map chapter-votes
    { chapter-id: uint, voter: principal }
    { weight: uint, voted-at: uint }
)

;; Author registry
(define-map authors
    { author: principal }
    { story-count: uint, reputation: uint, active: bool }
)

;; public functions
;;

;; Register as an author
(define-public (register-author)
    (let
        (
            (caller tx-sender)
        )
        (asserts! (is-none (map-get? authors { author: caller })) err-already-exists)
        (ok (map-set authors
            { author: caller }
            { story-count: u0, reputation: u0, active: true }
        ))
    )
)

;; Create a new story
(define-public (create-story (title (string-ascii 100)) (description (string-utf8 500)))
    (let
        (
            (new-story-id (+ (var-get story-count) u1))
            (caller tx-sender)
            (author-data (unwrap! (map-get? authors { author: caller }) err-unauthorized))
        )
        (asserts! (> (len title) u0) err-invalid-params)
        (map-set stories
            { story-id: new-story-id }
            {
                author: caller,
                title: title,
                description: description,
                active: true,
                total-chapters: u0,
                created-at: stacks-block-height
            }
        )
        (map-set authors
            { author: caller }
            (merge author-data { story-count: (+ (get story-count author-data) u1) })
        )
        (var-set story-count new-story-id)
        (ok new-story-id)
    )
)

;; Add a chapter to a story
(define-public (add-chapter
    (story-id uint)
    (title (string-ascii 100))
    (content-hash (string-ascii 64))
)
    (let
        (
            (story (unwrap! (map-get? stories { story-id: story-id }) err-not-found))
            (caller tx-sender)
            (new-chapter-id (+ (var-get chapter-count) u1))
            (new-chapter-number (+ (get total-chapters story) u1))
        )
        (asserts! (is-eq caller (get author story)) err-unauthorized)
        (asserts! (get active story) err-voting-closed)
        (asserts! (> (len title) u0) err-invalid-params)
        (asserts! (> (len content-hash) u0) err-invalid-params)

        (map-set chapters
            { chapter-id: new-chapter-id }
            {
                story-id: story-id,
                chapter-number: new-chapter-number,
                title: title,
                content-hash: content-hash,
                author: caller,
                vote-count: u0,
                total-weight: u0,
                published: true,
                created-at: stacks-block-height
            }
        )
        (map-set stories
            { story-id: story-id }
            (merge story { total-chapters: new-chapter-number })
        )
        (var-set chapter-count new-chapter-id)
        (ok new-chapter-id)
    )
)

;; Create a narrative choice for readers to vote on
(define-public (create-narrative-choice
    (story-id uint)
    (chapter-id uint)
    (description (string-utf8 200))
    (deadline uint)
)
    (let
        (
            (story (unwrap! (map-get? stories { story-id: story-id }) err-not-found))
            (chapter (unwrap! (map-get? chapters { chapter-id: chapter-id }) err-not-found))
            (caller tx-sender)
            (new-choice-id (+ (var-get choice-count) u1))
        )
        (asserts! (is-eq caller (get author story)) err-unauthorized)
        (asserts! (is-eq story-id (get story-id chapter)) err-invalid-params)
        (asserts! (> (len description) u0) err-invalid-params)
        (asserts! (> deadline stacks-block-height) err-invalid-params)

        (map-set narrative-choices
            { choice-id: new-choice-id }
            {
                story-id: story-id,
                chapter-id: chapter-id,
                description: description,
                vote-count: u0,
                total-weight: u0,
                voting-open: true,
                created-by: caller,
                created-at: stacks-block-height,
                deadline: deadline
            }
        )
        (var-set choice-count new-choice-id)
        (ok new-choice-id)
    )
)

;; Allocate voting tokens to readers (governance function)
(define-public (allocate-tokens (reader principal) (amount uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> amount u0) err-invalid-params)
        (let
            (
                (current-balance (default-to { balance: u0 }
                    (map-get? reader-tokens { reader: reader })))
            )
            (ok (map-set reader-tokens
                { reader: reader }
                { balance: (+ (get balance current-balance) amount) }
            ))
        )
    )
)

;; Vote on a narrative choice with token weight
(define-public (vote-on-choice (choice-id uint) (weight uint))
    (let
        (
            (choice (unwrap! (map-get? narrative-choices { choice-id: choice-id }) err-not-found))
            (caller tx-sender)
            (reader-balance (unwrap! (map-get? reader-tokens { reader: caller }) err-insufficient-tokens))
            (existing-vote (map-get? choice-votes { choice-id: choice-id, voter: caller }))
        )
        (asserts! (get voting-open choice) err-voting-closed)
        (asserts! (<= stacks-block-height (get deadline choice)) err-voting-closed)
        (asserts! (> weight u0) err-invalid-vote)
        (asserts! (>= (get balance reader-balance) weight) err-insufficient-tokens)
        (asserts! (is-none existing-vote) err-already-exists)

        ;; Record the vote
        (map-set choice-votes
            { choice-id: choice-id, voter: caller }
            { weight: weight, voted-at: stacks-block-height }
        )

        ;; Update choice totals
        (map-set narrative-choices
            { choice-id: choice-id }
            (merge choice {
                vote-count: (+ (get vote-count choice) u1),
                total-weight: (+ (get total-weight choice) weight)
            })
        )

        ;; Deduct tokens from reader
        (map-set reader-tokens
            { reader: caller }
            { balance: (- (get balance reader-balance) weight) }
        )

        (ok true)
    )
)

;; Vote on chapter prioritization
(define-public (vote-on-chapter (chapter-id uint) (weight uint))
    (let
        (
            (chapter (unwrap! (map-get? chapters { chapter-id: chapter-id }) err-not-found))
            (caller tx-sender)
            (reader-balance (unwrap! (map-get? reader-tokens { reader: caller }) err-insufficient-tokens))
            (existing-vote (map-get? chapter-votes { chapter-id: chapter-id, voter: caller }))
        )
        (asserts! (get published chapter) err-voting-closed)
        (asserts! (> weight u0) err-invalid-vote)
        (asserts! (>= (get balance reader-balance) weight) err-insufficient-tokens)
        (asserts! (is-none existing-vote) err-already-exists)

        ;; Record the vote
        (map-set chapter-votes
            { chapter-id: chapter-id, voter: caller }
            { weight: weight, voted-at: stacks-block-height }
        )

        ;; Update chapter totals
        (map-set chapters
            { chapter-id: chapter-id }
            (merge chapter {
                vote-count: (+ (get vote-count chapter) u1),
                total-weight: (+ (get total-weight chapter) weight)
            })
        )

        ;; Deduct tokens from reader
        (map-set reader-tokens
            { reader: caller }
            { balance: (- (get balance reader-balance) weight) }
        )

        (ok true)
    )
)

;; Close voting on a narrative choice
(define-public (close-choice-voting (choice-id uint))
    (let
        (
            (choice (unwrap! (map-get? narrative-choices { choice-id: choice-id }) err-not-found))
            (caller tx-sender)
        )
        (asserts! (is-eq caller (get created-by choice)) err-unauthorized)
        (asserts! (get voting-open choice) err-voting-closed)

        (ok (map-set narrative-choices
            { choice-id: choice-id }
            (merge choice { voting-open: false })
        ))
    )
)

;; Deactivate a story
(define-public (deactivate-story (story-id uint))
    (let
        (
            (story (unwrap! (map-get? stories { story-id: story-id }) err-not-found))
            (caller tx-sender)
        )
        (asserts! (is-eq caller (get author story)) err-unauthorized)

        (ok (map-set stories
            { story-id: story-id }
            (merge story { active: false })
        ))
    )
)

;; read only functions
;;

;; Get story details
(define-read-only (get-story (story-id uint))
    (ok (map-get? stories { story-id: story-id }))
)

;; Get chapter details
(define-read-only (get-chapter (chapter-id uint))
    (ok (map-get? chapters { chapter-id: chapter-id }))
)

;; Get narrative choice details
(define-read-only (get-narrative-choice (choice-id uint))
    (ok (map-get? narrative-choices { choice-id: choice-id }))
)

;; Get reader token balance
(define-read-only (get-reader-balance (reader principal))
    (ok (map-get? reader-tokens { reader: reader }))
)

;; Get author info
(define-read-only (get-author-info (author principal))
    (ok (map-get? authors { author: author }))
)

;; Get vote on a choice
(define-read-only (get-choice-vote (choice-id uint) (voter principal))
    (ok (map-get? choice-votes { choice-id: choice-id, voter: voter }))
)

;; Get vote on a chapter
(define-read-only (get-chapter-vote (chapter-id uint) (voter principal))
    (ok (map-get? chapter-votes { chapter-id: chapter-id, voter: voter }))
)

;; Get current counts
(define-read-only (get-story-count)
    (ok (var-get story-count))
)

(define-read-only (get-chapter-count)
    (ok (var-get chapter-count))
)

(define-read-only (get-choice-count)
    (ok (var-get choice-count))
)

;; private functions
;;
