;; title: CarbonOption
;; version: 1.0.0
;; summary: Options trading on carbon credit prices for advanced hedging strategies
;; description: Allows users to create, buy, and exercise call and put options on carbon credits

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-OPTION-NOT-FOUND (err u101))
(define-constant ERR-OPTION-EXPIRED (err u102))
(define-constant ERR-OPTION-NOT-EXPIRED (err u103))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u104))
(define-constant ERR-ALREADY-EXERCISED (err u105))
(define-constant ERR-INVALID-STRIKE-PRICE (err u106))
(define-constant ERR-INVALID-EXPIRATION (err u107))
(define-constant ERR-OPTION-NOT-IN-MONEY (err u108))
(define-constant ERR-TRANSFER-FAILED (err u109))

;; Option types
(define-constant OPTION-TYPE-CALL u1)
(define-constant OPTION-TYPE-PUT u2)

;; Data Variables
(define-data-var next-option-id uint u1)
(define-data-var current-carbon-price uint u1000000) ;; Price in micro-units (1 STX = 1,000,000 micro-STX)
(define-data-var platform-fee-percentage uint u200) ;; 2% fee (200 basis points)

;; Data Maps
(define-map options
  { option-id: uint }
  {
    option-type: uint,           ;; 1 = call, 2 = put
    writer: principal,           ;; Option seller
    holder: (optional principal), ;; Option buyer (optional until purchased)
    strike-price: uint,          ;; Strike price in micro-units
    premium: uint,               ;; Premium to purchase option
    expiration: uint,            ;; Block height for expiration
    carbon-credits: uint,        ;; Number of carbon credits
    exercised: bool,             ;; Whether option has been exercised
    collateral: uint             ;; Collateral locked by writer
  }
)

(define-map user-option-positions
  { user: principal }
  { option-ids: (list 100 uint) }
)

;; Private Functions

(define-private (add-option-to-user (user principal) (option-id uint))
  (let
    (
      (current-options (default-to { option-ids: (list) } (map-get? user-option-positions { user: user })))
    )
    (map-set user-option-positions
      { user: user }
      { option-ids: (unwrap-panic (as-max-len? (append (get option-ids current-options) option-id) u100)) }
    )
  )
)

(define-private (calculate-platform-fee (amount uint))
  (/ (* amount (var-get platform-fee-percentage)) u10000)
)

;; Read-Only Functions

(define-read-only (get-option (option-id uint))
  (map-get? options { option-id: option-id })
)

(define-read-only (get-current-carbon-price)
  (ok (var-get current-carbon-price))
)

(define-read-only (get-user-options (user principal))
  (ok (default-to { option-ids: (list) } (map-get? user-option-positions { user: user })))
)

(define-read-only (is-option-in-money (option-id uint))
  (let
    (
      (option-data (unwrap! (get-option option-id) ERR-OPTION-NOT-FOUND))
      (current-price (var-get current-carbon-price))
      (strike (get strike-price option-data))
      (opt-type (get option-type option-data))
    )
    (ok
      (if (is-eq opt-type OPTION-TYPE-CALL)
        (> current-price strike)
        (< current-price strike)
      )
    )
  )
)

(define-read-only (calculate-option-payoff (option-id uint))
  (let
    (
      (option-data (unwrap! (get-option option-id) ERR-OPTION-NOT-FOUND))
      (current-price (var-get current-carbon-price))
      (strike (get strike-price option-data))
      (credits (get carbon-credits option-data))
      (opt-type (get option-type option-data))
    )
    (ok
      (if (is-eq opt-type OPTION-TYPE-CALL)
        ;; Call option: max(0, (current-price - strike) * credits)
        (if (> current-price strike)
          (* (- current-price strike) credits)
          u0
        )
        ;; Put option: max(0, (strike - current-price) * credits)
        (if (< current-price strike)
          (* (- strike current-price) credits)
          u0
        )
      )
    )
  )
)

;; Public Functions

;; Create a new call option
(define-public (create-call-option (strike-price uint) (premium uint) (expiration uint) (carbon-credits uint))
  (let
    (
      (option-id (var-get next-option-id))
      (collateral (* (- strike-price (var-get current-carbon-price)) carbon-credits))
    )
    ;; Validations
    (asserts! (> strike-price u0) ERR-INVALID-STRIKE-PRICE)
    (asserts! (> expiration stacks-block-height) ERR-INVALID-EXPIRATION)
    (asserts! (> carbon-credits u0) ERR-INVALID-STRIKE-PRICE)

    ;; Lock collateral from option writer
    (try! (stx-transfer? collateral tx-sender (as-contract tx-sender)))

    ;; Create option
    (map-set options
      { option-id: option-id }
      {
        option-type: OPTION-TYPE-CALL,
        writer: tx-sender,
        holder: none,
        strike-price: strike-price,
        premium: premium,
        expiration: expiration,
        carbon-credits: carbon-credits,
        exercised: false,
        collateral: collateral
      }
    )

    ;; Update next option ID
    (var-set next-option-id (+ option-id u1))

    ;; Add to user's positions
    (add-option-to-user tx-sender option-id)

    (ok option-id)
  )
)

;; Create a new put option
(define-public (create-put-option (strike-price uint) (premium uint) (expiration uint) (carbon-credits uint))
  (let
    (
      (option-id (var-get next-option-id))
      (collateral (* strike-price carbon-credits))
    )
    ;; Validations
    (asserts! (> strike-price u0) ERR-INVALID-STRIKE-PRICE)
    (asserts! (> expiration stacks-block-height) ERR-INVALID-EXPIRATION)
    (asserts! (> carbon-credits u0) ERR-INVALID-STRIKE-PRICE)

    ;; Lock collateral from option writer
    (try! (stx-transfer? collateral tx-sender (as-contract tx-sender)))

    ;; Create option
    (map-set options
      { option-id: option-id }
      {
        option-type: OPTION-TYPE-PUT,
        writer: tx-sender,
        holder: none,
        strike-price: strike-price,
        premium: premium,
        expiration: expiration,
        carbon-credits: carbon-credits,
        exercised: false,
        collateral: collateral
      }
    )

    ;; Update next option ID
    (var-set next-option-id (+ option-id u1))

    ;; Add to user's positions
    (add-option-to-user tx-sender option-id)

    (ok option-id)
  )
)

;; Buy an option by paying the premium
(define-public (buy-option (option-id uint))
  (let
    (
      (option-data (unwrap! (get-option option-id) ERR-OPTION-NOT-FOUND))
      (premium (get premium option-data))
      (writer (get writer option-data))
      (platform-fee (calculate-platform-fee premium))
      (writer-payment (- premium platform-fee))
    )
    ;; Validations
    (asserts! (is-none (get holder option-data)) ERR-NOT-AUTHORIZED)
    (asserts! (< stacks-block-height (get expiration option-data)) ERR-OPTION-EXPIRED)

    ;; Transfer premium to writer (minus platform fee)
    (try! (stx-transfer? writer-payment tx-sender writer))

    ;; Transfer platform fee to contract owner
    (try! (stx-transfer? platform-fee tx-sender CONTRACT-OWNER))

    ;; Update option holder
    (map-set options
      { option-id: option-id }
      (merge option-data { holder: (some tx-sender) })
    )

    ;; Add to buyer's positions
    (add-option-to-user tx-sender option-id)

    (ok true)
  )
)

;; Exercise an option (only by holder before expiration)
(define-public (exercise-option (option-id uint))
  (let
    (
      (option-data (unwrap! (get-option option-id) ERR-OPTION-NOT-FOUND))
      (holder (unwrap! (get holder option-data) ERR-NOT-AUTHORIZED))
      (payoff (unwrap! (calculate-option-payoff option-id) ERR-OPTION-NOT-FOUND))
    )
    ;; Validations
    (asserts! (is-eq tx-sender holder) ERR-NOT-AUTHORIZED)
    (asserts! (< stacks-block-height (get expiration option-data)) ERR-OPTION-EXPIRED)
    (asserts! (not (get exercised option-data)) ERR-ALREADY-EXERCISED)
    (asserts! (> payoff u0) ERR-OPTION-NOT-IN-MONEY)

    ;; Transfer payoff to option holder
    (try! (as-contract (stx-transfer? payoff tx-sender holder)))

    ;; Return remaining collateral to writer
    (let
      (
        (remaining-collateral (- (get collateral option-data) payoff))
      )
      (if (> remaining-collateral u0)
        (try! (as-contract (stx-transfer? remaining-collateral tx-sender (get writer option-data))))
        true
      )
    )

    ;; Mark as exercised
    (map-set options
      { option-id: option-id }
      (merge option-data { exercised: true })
    )

    (ok payoff)
  )
)

;; Settle expired option (return collateral to writer if not exercised)
(define-public (settle-expired-option (option-id uint))
  (let
    (
      (option-data (unwrap! (get-option option-id) ERR-OPTION-NOT-FOUND))
      (writer (get writer option-data))
    )
    ;; Validations
    (asserts! (>= stacks-block-height (get expiration option-data)) ERR-OPTION-NOT-EXPIRED)
    (asserts! (not (get exercised option-data)) ERR-ALREADY-EXERCISED)

    ;; Return collateral to writer
    (try! (as-contract (stx-transfer? (get collateral option-data) tx-sender writer)))

    ;; Mark as exercised (settled)
    (map-set options
      { option-id: option-id }
      (merge option-data { exercised: true })
    )

    (ok true)
  )
)

;; Update carbon credit price (only contract owner - in production this would use an oracle)
(define-public (update-carbon-price (new-price uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> new-price u0) ERR-INVALID-STRIKE-PRICE)
    (var-set current-carbon-price new-price)
    (ok true)
  )
)

;; Update platform fee (only contract owner)
(define-public (update-platform-fee (new-fee-percentage uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-fee-percentage u1000) ERR-INVALID-STRIKE-PRICE) ;; Max 10%
    (var-set platform-fee-percentage new-fee-percentage)
    (ok true)
  )
)
