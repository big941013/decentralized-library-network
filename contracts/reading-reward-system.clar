;; Reading Reward System Contract
;; Manage reader rewards, author royalties, lending mechanics, and content curation

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u800))
(define-constant err-invalid-reader (err u801))
(define-constant err-content-not-available (err u802))
(define-constant err-insufficient-payment (err u803))
(define-constant err-review-already-exists (err u804))
(define-constant err-loan-not-found (err u805))
(define-constant err-overdue-loan (err u806))

;; Token Constants
(define-constant reader-token-name "Reader Token")
(define-constant reader-token-symbol "READ")
(define-constant token-decimals u6)
(define-constant total-supply u1000000000000)

;; Data Variables
(define-data-var next-reader-id uint u1)
(define-data-var next-loan-id uint u1)
(define-data-var next-review-id uint u1)
(define-data-var review-reward-amount uint u50000) ;; 50 READ tokens
(define-data-var recommendation-reward uint u25000) ;; 25 READ tokens
(define-data-var loan-duration-blocks uint u1000) ;; ~1 week

;; Token Maps
(define-map token-balances principal uint)
(define-map token-allowances { owner: principal, spender: principal } uint)

;; Reader Maps
(define-map registered-readers
  { reader-id: uint }
  {
    reader-address: principal,
    username: (string-ascii 50),
    registration-date: uint,
    reading-level: (string-ascii 20),
    total-books-read: uint,
    total-reviews-written: uint,
    reputation-score: uint,
    tokens-earned: uint,
    is-active: bool
  }
)

(define-map reader-lookup
  { reader-address: principal }
  { reader-id: uint }
)

(define-map book-loans
  { loan-id: uint }
  {
    reader-id: uint,
    content-id: uint,
    loan-start: uint,
    loan-duration: uint,
    due-date: uint,
    returned: bool,
    late-fee: uint
  }
)

(define-map book-reviews
  { review-id: uint }
  {
    content-id: uint,
    reviewer-id: uint,
    rating: uint,
    review-text: (string-ascii 1000),
    review-date: uint,
    helpfulness-votes: uint,
    verified-purchase: bool,
    reward-claimed: bool
  }
)

(define-map content-recommendations
  { recommender-id: uint, content-id: uint }
  {
    recommendation-text: (string-ascii 500),
    target-audience: (string-ascii 100),
    recommendation-date: uint,
    clicks-generated: uint,
    conversions: uint,
    reward-earned: uint
  }
)

(define-map author-royalties
  { author-id: uint, content-id: uint }
  {
    total-sales: uint,
    gross-revenue: uint,
    platform-fee: uint,
    net-royalties: uint,
    last-payout: uint,
    pending-payout: uint
  }
)

(define-map reading-achievements
  { reader-id: uint }
  {
    books-completed: uint,
    genres-explored: uint,
    review-quality-score: uint,
    community-contributions: uint,
    achievement-level: (string-ascii 20),
    badges-earned: (list 10 (string-ascii 30))
  }
)

;; SIP-010 Token Functions

(define-public (transfer (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
  (let
    (
      (sender-balance (get-balance sender))
    )
    (asserts! (>= sender-balance amount) (err u1))
    (if (is-eq sender recipient)
      (ok true)
      (begin
        (map-set token-balances sender (- sender-balance amount))
        (map-set token-balances recipient (+ (get-balance recipient) amount))
        (print { type: "sip010-transfer", sender: sender, recipient: recipient, amount: amount, memo: memo })
        (ok true)
      )
    )
  )
)

(define-read-only (get-name)
  (ok reader-token-name)
)

(define-read-only (get-symbol)
  (ok reader-token-symbol)
)

(define-read-only (get-decimals)
  (ok token-decimals)
)

(define-read-only (get-balance (account principal))
  (default-to u0 (map-get? token-balances account))
)

(define-read-only (get-total-supply)
  (ok total-supply)
)

(define-read-only (get-token-uri)
  (ok none)
)

;; Reader Functions

;; Register as a reader
(define-public (register-reader
  (username (string-ascii 50)))
  (let
    (
      (reader-id (var-get next-reader-id))
    )
    (asserts! (is-none (map-get? reader-lookup { reader-address: tx-sender })) err-invalid-reader)
    
    (map-set registered-readers
      { reader-id: reader-id }
      {
        reader-address: tx-sender,
        username: username,
        registration-date: block-height,
        reading-level: "beginner",
        total-books-read: u0,
        total-reviews-written: u0,
        reputation-score: u100,
        tokens-earned: u0,
        is-active: true
      }
    )
    
    (map-set reader-lookup
      { reader-address: tx-sender }
      { reader-id: reader-id }
    )
    
    ;; Give welcome bonus tokens
    (map-set token-balances tx-sender (+ (get-balance tx-sender) u100000))
    
    (var-set next-reader-id (+ reader-id u1))
    (ok reader-id)
  )
)

;; Borrow a book
(define-public (borrow-book
  (content-id uint)
  (loan-duration uint))
  (let
    (
      (loan-id (var-get next-loan-id))
      (reader-lookup-data (unwrap! (map-get? reader-lookup { reader-address: tx-sender }) err-invalid-reader))
      (reader-id (get reader-id reader-lookup-data))
      (due-date (+ block-height loan-duration))
    )
    (asserts! (<= loan-duration (var-get loan-duration-blocks)) err-overdue-loan)
    
    (map-set book-loans
      { loan-id: loan-id }
      {
        reader-id: reader-id,
        content-id: content-id,
        loan-start: block-height,
        loan-duration: loan-duration,
        due-date: due-date,
        returned: false,
        late-fee: u0
      }
    )
    
    (var-set next-loan-id (+ loan-id u1))
    (ok loan-id)
  )
)

;; Return a borrowed book
(define-public (return-book (loan-id uint))
  (let
    (
      (loan-data (unwrap! (map-get? book-loans { loan-id: loan-id }) err-loan-not-found))
      (reader-lookup-data (unwrap! (map-get? reader-lookup { reader-address: tx-sender }) err-invalid-reader))
      (reader-id (get reader-id reader-lookup-data))
      (reader-data (unwrap! (map-get? registered-readers { reader-id: reader-id }) err-invalid-reader))
    )
    (asserts! (is-eq (get reader-id loan-data) reader-id) err-invalid-reader)
    (asserts! (not (get returned loan-data)) err-loan-not-found)
    
    ;; Calculate late fee if overdue
    (let
      (
        (is-overdue (> block-height (get due-date loan-data)))
        (late-fee (if is-overdue u10000 u0)) ;; 10 READ penalty for late return
      )
      (map-set book-loans
        { loan-id: loan-id }
        (merge loan-data {
          returned: true,
          late-fee: late-fee
        })
      )
      
      ;; Update reader stats
      (map-set registered-readers
        { reader-id: reader-id }
        (merge reader-data {
          total-books-read: (+ (get total-books-read reader-data) u1)
        })
      )
      
      ;; Apply late fee if applicable
      (if is-overdue
        (map-set token-balances tx-sender (- (get-balance tx-sender) late-fee))
        true
      )
      
      (ok true)
    )
  )
)

;; Write a book review
(define-public (write-review
  (content-id uint)
  (rating uint)
  (review-text (string-ascii 1000))
  (verified-purchase bool))
  (let
    (
      (review-id (var-get next-review-id))
      (reader-lookup-data (unwrap! (map-get? reader-lookup { reader-address: tx-sender }) err-invalid-reader))
      (reviewer-id (get reader-id reader-lookup-data))
      (reader-data (unwrap! (map-get? registered-readers { reader-id: reviewer-id }) err-invalid-reader))
    )
    (asserts! (and (>= rating u1) (<= rating u5)) err-invalid-reader)
    
    (map-set book-reviews
      { review-id: review-id }
      {
        content-id: content-id,
        reviewer-id: reviewer-id,
        rating: rating,
        review-text: review-text,
        review-date: block-height,
        helpfulness-votes: u0,
        verified-purchase: verified-purchase,
        reward-claimed: false
      }
    )
    
    ;; Update reader stats
    (map-set registered-readers
      { reader-id: reviewer-id }
      (merge reader-data {
        total-reviews-written: (+ (get total-reviews-written reader-data) u1),
        reputation-score: (+ (get reputation-score reader-data) u5),
        tokens-earned: (+ (get tokens-earned reader-data) (var-get review-reward-amount))
      })
    )
    
    ;; Award review tokens
    (map-set token-balances tx-sender (+ (get-balance tx-sender) (var-get review-reward-amount)))
    
    (var-set next-review-id (+ review-id u1))
    (ok review-id)
  )
)

;; Create content recommendation
(define-public (create-recommendation
  (content-id uint)
  (recommendation-text (string-ascii 500))
  (target-audience (string-ascii 100)))
  (let
    (
      (reader-lookup-data (unwrap! (map-get? reader-lookup { reader-address: tx-sender }) err-invalid-reader))
      (recommender-id (get reader-id reader-lookup-data))
    )
    (map-set content-recommendations
      { recommender-id: recommender-id, content-id: content-id }
      {
        recommendation-text: recommendation-text,
        target-audience: target-audience,
        recommendation-date: block-height,
        clicks-generated: u0,
        conversions: u0,
        reward-earned: u0
      }
    )
    
    ;; Award recommendation tokens
    (map-set token-balances tx-sender (+ (get-balance tx-sender) (var-get recommendation-reward)))
    
    (ok true)
  )
)

;; Process author royalty payout
(define-public (process-royalty-payout
  (author-id uint)
  (content-id uint)
  (sale-amount uint)
  (royalty-percentage uint))
  (let
    (
      (platform-fee-amount (/ (* sale-amount u5) u100))
      (royalty-amount (/ (* sale-amount royalty-percentage) u100))
      (net-royalty (- royalty-amount platform-fee-amount))
      (royalty-data (default-to
        { total-sales: u0, gross-revenue: u0, platform-fee: u0, net-royalties: u0, last-payout: u0, pending-payout: u0 }
        (map-get? author-royalties { author-id: author-id, content-id: content-id })
      ))
    )
    (map-set author-royalties
      { author-id: author-id, content-id: content-id }
      (merge royalty-data {
        total-sales: (+ (get total-sales royalty-data) u1),
        gross-revenue: (+ (get gross-revenue royalty-data) sale-amount),
        platform-fee: (+ (get platform-fee royalty-data) platform-fee-amount),
        net-royalties: (+ (get net-royalties royalty-data) net-royalty),
        pending-payout: (+ (get pending-payout royalty-data) net-royalty)
      })
    )
    (ok net-royalty)
  )
)

;; Vote on review helpfulness
(define-public (vote-review-helpful (review-id uint))
  (let
    (
      (review-data (unwrap! (map-get? book-reviews { review-id: review-id }) err-review-already-exists))
    )
    (map-set book-reviews
      { review-id: review-id }
      (merge review-data {
        helpfulness-votes: (+ (get helpfulness-votes review-data) u1)
      })
    )
    (ok true)
  )
)

;; Read-only Functions

;; Get reader details
(define-read-only (get-reader (reader-id uint))
  (map-get? registered-readers { reader-id: reader-id })
)

;; Get reader by address
(define-read-only (get-reader-by-address (reader-address principal))
  (match (map-get? reader-lookup { reader-address: reader-address })
    lookup-data
    (map-get? registered-readers { reader-id: (get reader-id lookup-data) })
    none
  )
)

;; Get loan details
(define-read-only (get-loan (loan-id uint))
  (map-get? book-loans { loan-id: loan-id })
)

;; Get review details
(define-read-only (get-review (review-id uint))
  (map-get? book-reviews { review-id: review-id })
)

;; Get recommendation
(define-read-only (get-recommendation (recommender-id uint) (content-id uint))
  (map-get? content-recommendations { recommender-id: recommender-id, content-id: content-id })
)

;; Get author royalty info
(define-read-only (get-author-royalties (author-id uint) (content-id uint))
  (map-get? author-royalties { author-id: author-id, content-id: content-id })
)

;; Get reader achievements
(define-read-only (get-achievements (reader-id uint))
  (map-get? reading-achievements { reader-id: reader-id })
)

;; Get system statistics
(define-read-only (get-system-stats)
  {
    total-readers: (- (var-get next-reader-id) u1),
    total-loans: (- (var-get next-loan-id) u1),
    total-reviews: (- (var-get next-review-id) u1),
    review-reward: (var-get review-reward-amount),
    recommendation-reward: (var-get recommendation-reward)
  }
)

