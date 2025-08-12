;; Freezer Meal Prep Coordination System
;; Core contract for managing bulk cooking sessions between neighbors

(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-INVALID-AMOUNT (err u400))

;; Recipe storage
(define-map recipes
  { recipe-id: uint }
  {
    name: (string-ascii 64),
    creator: principal,
    ingredients: (string-ascii 512),
    servings: uint,
    cost-per-serving: uint,
    created-at: uint
  })

;; Cooking session coordination
(define-map cooking-sessions
  { session-id: uint }
  {
    recipe-id: uint,
    organizer: principal,
    total-cost: uint,
    participant-count: uint,
    scheduled-block: uint,
    status: (string-ascii 16)
  })

;; Participant tracking and cost splitting
(define-map session-participants
  { session-id: uint, participant: principal }
  {
    portions-requested: uint,
    amount-owed: uint,
    paid: bool,
    storage-location: (string-ascii 32)
  })

;; Storage allocation tracking
(define-map storage-allocations
  { session-id: uint, location: (string-ascii 32) }
  {
    capacity: uint,
    allocated: uint,
    owner: principal
  })

(define-data-var recipe-counter uint u0)
(define-data-var session-counter uint u0)

;; Create new recipe
(define-public (create-recipe (name (string-ascii 64)) (ingredients (string-ascii 512)) (servings uint) (cost-per-serving uint))
  (let ((recipe-id (+ (var-get recipe-counter) u1)))
    (asserts! (> servings u0) ERR-INVALID-AMOUNT)
    (asserts! (> cost-per-serving u0) ERR-INVALID-AMOUNT)
    (map-insert recipes
      { recipe-id: recipe-id }
      {
        name: name,
        creator: tx-sender,
        ingredients: ingredients,
        servings: servings,
        cost-per-serving: cost-per-serving,
        created-at: stacks-block-height
      })
    (var-set recipe-counter recipe-id)
    (ok recipe-id)))

;; Organize cooking session
(define-public (organize-session (recipe-id uint) (scheduled-block uint))
  (let ((session-id (+ (var-get session-counter) u1)))
    (asserts! (is-some (map-get? recipes { recipe-id: recipe-id })) ERR-NOT-FOUND)
    (asserts! (> scheduled-block stacks-block-height) ERR-INVALID-AMOUNT)
    (map-insert cooking-sessions
      { session-id: session-id }
      {
        recipe-id: recipe-id,
        organizer: tx-sender,
        total-cost: u0,
        participant-count: u0,
        scheduled-block: scheduled-block,
        status: "planning"
      })
    (var-set session-counter session-id)
    (ok session-id)))

;; Join cooking session
(define-public (join-session (session-id uint) (portions uint) (storage-location (string-ascii 32)))
  (let ((session (unwrap! (map-get? cooking-sessions { session-id: session-id }) ERR-NOT-FOUND))
        (recipe (unwrap! (map-get? recipes { recipe-id: (get recipe-id session) }) ERR-NOT-FOUND))
        (cost-owed (* portions (get cost-per-serving recipe))))
    (asserts! (> portions u0) ERR-INVALID-AMOUNT)
    (asserts! (is-none (map-get? session-participants { session-id: session-id, participant: tx-sender })) ERR-ALREADY-EXISTS)
    (map-insert session-participants
      { session-id: session-id, participant: tx-sender }
      {
        portions-requested: portions,
        amount-owed: cost-owed,
        paid: false,
        storage-location: storage-location
      })
    (map-set cooking-sessions
      { session-id: session-id }
      (merge session {
        participant-count: (+ (get participant-count session) u1),
        total-cost: (+ (get total-cost session) cost-owed)
      }))
    (ok true)))

;; Allocate storage space
(define-public (allocate-storage (session-id uint) (location (string-ascii 32)) (capacity uint))
  (let ((session (unwrap! (map-get? cooking-sessions { session-id: session-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get organizer session)) ERR-UNAUTHORIZED)
    (asserts! (> capacity u0) ERR-INVALID-AMOUNT)
    (map-insert storage-allocations
      { session-id: session-id, location: location }
      {
        capacity: capacity,
        allocated: u0,
        owner: tx-sender
      })
    (ok true)))

;; Mark payment as received
(define-public (mark-payment (session-id uint) (participant principal))
  (let ((session (unwrap! (map-get? cooking-sessions { session-id: session-id }) ERR-NOT-FOUND))
        (participant-data (unwrap! (map-get? session-participants { session-id: session-id, participant: participant }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get organizer session)) ERR-UNAUTHORIZED)
    (map-set session-participants
      { session-id: session-id, participant: participant }
      (merge participant-data { paid: true }))
    (ok true)))

;; Read-only functions
(define-read-only (get-recipe (recipe-id uint))
  (map-get? recipes { recipe-id: recipe-id }))

(define-read-only (get-session (session-id uint))
  (map-get? cooking-sessions { session-id: session-id }))

(define-read-only (get-participant-info (session-id uint) (participant principal))
  (map-get? session-participants { session-id: session-id, participant: participant }))

(define-read-only (get-storage-allocation (session-id uint) (location (string-ascii 32)))
  (map-get? storage-allocations { session-id: session-id, location: location }))
