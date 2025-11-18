;; Museum Entry NFT Pass with Exclusive Perks
;; A comprehensive system for managing museum access through NFT-based passes

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-token-exists (err u102))
(define-constant err-token-not-found (err u103))
(define-constant err-invalid-price (err u104))
(define-constant err-payment-failed (err u105))
(define-constant err-pass-expired (err u106))
(define-constant err-pass-inactive (err u107))
(define-constant err-invalid-season (err u108))
(define-constant err-season-not-found (err u109))
(define-constant err-transfer-restricted (err u110))
(define-constant err-invalid-pass-type (err u111))
(define-constant err-already-checked-in (err u112))
(define-constant err-paused (err u113))
(define-constant err-perk-not-found (err u114))

;; Pass type constants
(define-constant pass-type-day u1)
(define-constant pass-type-seasonal u2)
(define-constant pass-type-permanent u3)

;; Data Variables
(define-data-var last-token-id uint u0)
(define-data-var contract-paused bool false)
(define-data-var day-pass-price uint u50000000) ;; 50 STX
(define-data-var seasonal-pass-price uint u200000000) ;; 200 STX
(define-data-var permanent-pass-price uint u1000000000) ;; 1000 STX
(define-data-var museum-operator principal contract-owner)
(define-data-var total-revenue uint u0)
(define-data-var current-season-id uint u0)

;; Data Maps

;; NFT ownership and metadata
(define-map token-owners uint principal)
(define-map pass-metadata 
  uint 
  {
    pass-type: uint,
    season-id: uint,
    mint-block: uint,
    expiration-block: uint,
    active: bool,
    companion-passes: uint,
    discount-percentage: uint,
    priority-access: bool,
    special-events: bool
  }
)

;; Season definitions
(define-map seasons
  uint
  {
    name: (string-ascii 50),
    start-block: uint,
    end-block: uint,
    active: bool,
    max-passes: uint,
    passes-sold: uint
  }
)

;; Entry verification records
(define-map entry-logs
  {token-id: uint, date: uint}
  {
    check-in-block: uint,
    verified-by: principal,
    companion-count: uint
  }
)

;; User statistics
(define-map user-stats
  principal
  {
    total-passes: uint,
    total-visits: uint,
    last-visit-block: uint,
    perks-used: uint
  }
)

;; Perk configurations
(define-map pass-perks
  uint ;; pass-type
  {
    exhibition-access: bool,
    priority-booking: bool,
    gift-shop-discount: uint,
    companion-passes: uint,
    special-events: bool,
    cafe-discount: uint
  }
)

;; Token URI storage
(define-map token-uris uint (string-ascii 256))

;; Blacklist for revoked passes
(define-map blacklisted-passes uint bool)

;; Read-only functions

(define-read-only (get-last-token-id)
  (ok (var-get last-token-id))
)

(define-read-only (get-token-owner (token-id uint))
  (ok (map-get? token-owners token-id))
)

(define-read-only (get-pass-metadata (token-id uint))
  (ok (map-get? pass-metadata token-id))
)

(define-read-only (get-season-info (season-id uint))
  (ok (map-get? seasons season-id))
)

(define-read-only (get-user-stats (user principal))
  (ok (map-get? user-stats user))
)

(define-read-only (get-pass-perks (pass-type uint))
  (ok (map-get? pass-perks pass-type))
)

(define-read-only (get-token-uri (token-id uint))
  (ok (map-get? token-uris token-id))
)

(define-read-only (is-contract-paused)
  (ok (var-get contract-paused))
)

(define-read-only (get-day-pass-price)
  (ok (var-get day-pass-price))
)

(define-read-only (get-seasonal-pass-price)
  (ok (var-get seasonal-pass-price))
)

(define-read-only (get-permanent-pass-price)
  (ok (var-get permanent-pass-price))
)

(define-read-only (get-total-revenue)
  (ok (var-get total-revenue))
)

(define-read-only (is-pass-valid (token-id uint))
  (let 
    (
      (metadata (unwrap! (map-get? pass-metadata token-id) (err err-token-not-found)))
      (is-blacklisted (default-to false (map-get? blacklisted-passes token-id)))
    )
    (ok (and 
      (get active metadata)
      (>= (get expiration-block metadata) stacks-block-height)
      (not is-blacklisted)
    ))
  )
)

(define-read-only (check-season-access (token-id uint) (season-id uint))
  (let
    (
      (metadata (unwrap! (map-get? pass-metadata token-id) (err err-token-not-found)))
      (season (unwrap! (map-get? seasons season-id) (err err-season-not-found)))
    )
    (ok (and
      (or 
        (is-eq (get pass-type metadata) pass-type-permanent)
        (is-eq (get season-id metadata) season-id)
      )
      (get active season)
      (>= stacks-block-height (get start-block season))
      (<= stacks-block-height (get end-block season))
    ))
  )
)

(define-read-only (get-entry-log (token-id uint) (date uint))
  (ok (map-get? entry-logs {token-id: token-id, date: date}))
)

(define-read-only (calculate-companion-allowance (token-id uint))
  (let
    (
      (metadata (unwrap! (map-get? pass-metadata token-id) (err err-token-not-found)))
    )
    (ok (get companion-passes metadata))
  )
)

;; Private functions

(define-private (increment-user-stats (user principal))
  (let
    (
      (current-stats (default-to 
        {total-passes: u0, total-visits: u0, last-visit-block: u0, perks-used: u0}
        (map-get? user-stats user)
      ))
    )
    (map-set user-stats user
      (merge current-stats {
        total-passes: (+ (get total-passes current-stats) u1)
      })
    )
  )
)

(define-private (record-visit (user principal) (token-id uint))
  (let
    (
      (current-stats (default-to 
        {total-passes: u0, total-visits: u0, last-visit-block: u0, perks-used: u0}
        (map-get? user-stats user)
      ))
    )
    (map-set user-stats user
      (merge current-stats {
        total-visits: (+ (get total-visits current-stats) u1),
        last-visit-block: stacks-block-height
      })
    )
  )
)

;; Public functions

(define-public (mint-day-pass (recipient principal))
  (let
    (
      (token-id (+ (var-get last-token-id) u1))
      (price (var-get day-pass-price))
      (perks (default-to 
        {exhibition-access: false, priority-booking: false, gift-shop-discount: u0, 
         companion-passes: u0, special-events: false, cafe-discount: u0}
        (map-get? pass-perks pass-type-day)
      ))
    )
    (asserts! (not (var-get contract-paused)) err-paused)
    (try! (stx-transfer? price tx-sender (as-contract tx-sender)))
    
    (map-set token-owners token-id recipient)
    (map-set pass-metadata token-id {
      pass-type: pass-type-day,
      season-id: u0,
      mint-block: stacks-block-height,
      expiration-block: (+ stacks-block-height u144), ;; ~1 day
      active: true,
      companion-passes: (get companion-passes perks),
      discount-percentage: (get gift-shop-discount perks),
      priority-access: (get priority-booking perks),
      special-events: (get special-events perks)
    })
    
    (var-set last-token-id token-id)
    (var-set total-revenue (+ (var-get total-revenue) price))
    (begin
      (increment-user-stats recipient)
      (ok token-id)
    )
  )
)

(define-public (mint-seasonal-pass (recipient principal) (season-id uint))
  (let
    (
      (token-id (+ (var-get last-token-id) u1))
      (price (var-get seasonal-pass-price))
      (season (unwrap! (map-get? seasons season-id) err-season-not-found))
      (perks (default-to 
        {exhibition-access: true, priority-booking: true, gift-shop-discount: u10, 
         companion-passes: u2, special-events: true, cafe-discount: u5}
        (map-get? pass-perks pass-type-seasonal)
      ))
    )
    (asserts! (not (var-get contract-paused)) err-paused)
    (asserts! (get active season) err-invalid-season)
    (asserts! (< (get passes-sold season) (get max-passes season)) err-invalid-season)
    (try! (stx-transfer? price tx-sender (as-contract tx-sender)))
    
    (map-set token-owners token-id recipient)
    (map-set pass-metadata token-id {
      pass-type: pass-type-seasonal,
      season-id: season-id,
      mint-block: stacks-block-height,
      expiration-block: (get end-block season),
      active: true,
      companion-passes: (get companion-passes perks),
      discount-percentage: (get gift-shop-discount perks),
      priority-access: (get priority-booking perks),
      special-events: (get special-events perks)
    })
    
    (map-set seasons season-id 
      (merge season {passes-sold: (+ (get passes-sold season) u1)})
    )
    
    (var-set last-token-id token-id)
    (var-set total-revenue (+ (var-get total-revenue) price))
    (begin
      (increment-user-stats recipient)
      (ok token-id)
    )
  )
)

(define-public (mint-permanent-pass (recipient principal))
  (let
    (
      (token-id (+ (var-get last-token-id) u1))
      (price (var-get permanent-pass-price))
      (perks (default-to 
        {exhibition-access: true, priority-booking: true, gift-shop-discount: u20, 
         companion-passes: u4, special-events: true, cafe-discount: u15}
        (map-get? pass-perks pass-type-permanent)
      ))
    )
    (asserts! (not (var-get contract-paused)) err-paused)
    (try! (stx-transfer? price tx-sender (as-contract tx-sender)))
    
    (map-set token-owners token-id recipient)
    (map-set pass-metadata token-id {
      pass-type: pass-type-permanent,
      season-id: u0,
      mint-block: stacks-block-height,
      expiration-block: u999999999, ;; Effectively permanent
      active: true,
      companion-passes: (get companion-passes perks),
      discount-percentage: (get gift-shop-discount perks),
      priority-access: (get priority-booking perks),
      special-events: (get special-events perks)
    })
    
    (var-set last-token-id token-id)
    (var-set total-revenue (+ (var-get total-revenue) price))
    (begin
      (increment-user-stats recipient)
      (ok token-id)
    )
  )
)

(define-public (verify-entry (token-id uint) (companion-count uint))
  (let
    (
      (owner (unwrap! (map-get? token-owners token-id) err-token-not-found))
      (metadata (unwrap! (map-get? pass-metadata token-id) err-token-not-found))
      (is-blacklisted (default-to false (map-get? blacklisted-passes token-id)))
      (today (/ stacks-block-height u144))
    )
    (asserts! (get active metadata) err-pass-inactive)
    (asserts! (>= (get expiration-block metadata) stacks-block-height) err-pass-expired)
    (asserts! (not is-blacklisted) err-pass-inactive)
    (asserts! (<= companion-count (get companion-passes metadata)) err-invalid-pass-type)
    
    (map-set entry-logs {token-id: token-id, date: today}
      {
        check-in-block: stacks-block-height,
        verified-by: tx-sender,
        companion-count: companion-count
      }
    )
    
    (begin
      (record-visit owner token-id)
      (ok true)
    )
  )
)

(define-public (create-season (name (string-ascii 50)) (start-block uint) (end-block uint) (max-passes uint))
  (let
    (
      (season-id (+ (var-get current-season-id) u1))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (< start-block end-block) err-invalid-season)
    
    (map-set seasons season-id {
      name: name,
      start-block: start-block,
      end-block: end-block,
      active: true,
      max-passes: max-passes,
      passes-sold: u0
    })
    
    (var-set current-season-id season-id)
    (ok season-id)
  )
)

(define-public (update-season-status (season-id uint) (active bool))
  (let
    (
      (season (unwrap! (map-get? seasons season-id) err-season-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set seasons season-id (merge season {active: active}))
    (ok true)
  )
)

(define-public (configure-pass-perks 
  (pass-type uint) 
  (exhibition bool) 
  (priority bool) 
  (gift-discount uint) 
  (companions uint)
  (events bool)
  (cafe-discount uint)
)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (or (is-eq pass-type pass-type-day) 
                  (is-eq pass-type pass-type-seasonal) 
                  (is-eq pass-type pass-type-permanent)) 
              err-invalid-pass-type)
    
    (map-set pass-perks pass-type {
      exhibition-access: exhibition,
      priority-booking: priority,
      gift-shop-discount: gift-discount,
      companion-passes: companions,
      special-events: events,
      cafe-discount: cafe-discount
    })
    (ok true)
  )
)

(define-public (update-pricing (pass-type uint) (new-price uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> new-price u0) err-invalid-price)
    
    (if (is-eq pass-type pass-type-day)
      (ok (var-set day-pass-price new-price))
      (if (is-eq pass-type pass-type-seasonal)
        (ok (var-set seasonal-pass-price new-price))
        (if (is-eq pass-type pass-type-permanent)
          (ok (var-set permanent-pass-price new-price))
          err-invalid-pass-type
        )
      )
    )
  )
)

(define-public (revoke-pass (token-id uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-some (map-get? token-owners token-id)) err-token-not-found)
    
    (map-set blacklisted-passes token-id true)
    (ok true)
  )
)

(define-public (restore-pass (token-id uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-some (map-get? token-owners token-id)) err-token-not-found)
    
    (map-set blacklisted-passes token-id false)
    (ok true)
  )
)

(define-public (set-token-uri (token-id uint) (uri (string-ascii 256)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-some (map-get? token-owners token-id)) err-token-not-found)
    
    (map-set token-uris token-id uri)
    (ok true)
  )
)

(define-public (toggle-pause)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set contract-paused (not (var-get contract-paused)))
    (ok (var-get contract-paused))
  )
)

(define-public (withdraw-revenue (amount uint) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= amount (var-get total-revenue)) err-payment-failed)
    
    (try! (as-contract (stx-transfer? amount tx-sender recipient)))
    (var-set total-revenue (- (var-get total-revenue) amount))
    (ok true)
  )
)

(define-public (transfer-ownership (new-owner principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set museum-operator new-owner)
    (ok true)
  )
)

(define-public (use-perk (token-id uint))
  (let
    (
      (owner (unwrap! (map-get? token-owners token-id) err-token-not-found))
      (current-stats (default-to 
        {total-passes: u0, total-visits: u0, last-visit-block: u0, perks-used: u0}
        (map-get? user-stats owner)
      ))
    )
    (asserts! (is-eq tx-sender owner) err-not-token-owner)
    (asserts! (unwrap! (is-pass-valid token-id) err-pass-expired) err-pass-expired)
    
    (map-set user-stats owner
      (merge current-stats {
        perks-used: (+ (get perks-used current-stats) u1)
      })
    )
    (ok true)
  )
)


;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

