;; Digital Content Registry Contract
;; Manage digital book publications, IP rights, content authenticity, and author attribution

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u700))
(define-constant err-invalid-author (err u701))
(define-constant err-content-not-found (err u702))
(define-constant err-unauthorized-access (err u703))
(define-constant err-content-already-exists (err u704))
(define-constant err-invalid-license (err u705))
(define-constant err-version-conflict (err u706))

;; Data Variables
(define-data-var next-content-id uint u1)
(define-data-var next-author-id uint u1)
(define-data-var total-books-registered uint u0)
(define-data-var platform-fee-percentage uint u5) ;; 5% platform fee

;; Data Maps
(define-map registered-authors
  { author-id: uint }
  {
    author-address: principal,
    pen-name: (string-ascii 100),
    bio: (string-ascii 500),
    registration-date: uint,
    total-works: uint,
    total-earnings: uint,
    verification-status: (string-ascii 20),
    is-active: bool
  }
)

(define-map author-lookup
  { author-address: principal }
  { author-id: uint }
)

(define-map digital-content
  { content-id: uint }
  {
    title: (string-ascii 200),
    author-id: uint,
    content-hash: (buff 32),
    metadata-uri: (string-ascii 256),
    genre: (string-ascii 50),
    publication-date: uint,
    isbn: (optional (string-ascii 20)),
    license-type: (string-ascii 30),
    price-per-access: uint,
    total-copies: uint,
    available-copies: uint,
    royalty-percentage: uint,
    is-public-domain: bool
  }
)

(define-map content-versions
  { content-id: uint, version: uint }
  {
    version-hash: (buff 32),
    changelog: (string-ascii 500),
    release-date: uint,
    is-current: bool
  }
)

(define-map intellectual-property-rights
  { content-id: uint }
  {
    copyright-holder: principal,
    copyright-date: uint,
    licensing-terms: (string-ascii 500),
    commercial-use-allowed: bool,
    derivative-works-allowed: bool,
    attribution-required: bool,
    expiration-date: (optional uint)
  }
)

(define-map content-authenticity
  { content-id: uint }
  {
    original-hash: (buff 32),
    verification-signatures: (list 5 (buff 65)),
    timestamp-proof: uint,
    authenticity-score: uint,
    verified-by-peers: uint
  }
)

(define-map content-analytics
  { content-id: uint }
  {
    total-downloads: uint,
    total-reads: uint,
    average-rating: uint,
    total-reviews: uint,
    revenue-generated: uint,
    last-accessed: uint
  }
)

;; Public Functions

;; Register as an author
(define-public (register-author
  (pen-name (string-ascii 100))
  (bio (string-ascii 500)))
  (let
    (
      (author-id (var-get next-author-id))
    )
    (asserts! (is-none (map-get? author-lookup { author-address: tx-sender })) err-invalid-author)
    
    (map-set registered-authors
      { author-id: author-id }
      {
        author-address: tx-sender,
        pen-name: pen-name,
        bio: bio,
        registration-date: block-height,
        total-works: u0,
        total-earnings: u0,
        verification-status: "pending",
        is-active: true
      }
    )
    
    (map-set author-lookup
      { author-address: tx-sender }
      { author-id: author-id }
    )
    
    (var-set next-author-id (+ author-id u1))
    (ok author-id)
  )
)

;; Register digital content
(define-public (register-content
  (title (string-ascii 200))
  (content-hash (buff 32))
  (metadata-uri (string-ascii 256))
  (genre (string-ascii 50))
  (isbn (optional (string-ascii 20)))
  (license-type (string-ascii 30))
  (price-per-access uint)
  (total-copies uint)
  (royalty-percentage uint)
  (is-public-domain bool))
  (let
    (
      (content-id (var-get next-content-id))
      (author-lookup-data (unwrap! (map-get? author-lookup { author-address: tx-sender }) err-invalid-author))
      (author-id (get author-id author-lookup-data))
      (author-data (unwrap! (map-get? registered-authors { author-id: author-id }) err-invalid-author))
    )
    (asserts! (<= royalty-percentage u100) err-invalid-license)
    
    ;; Register the content
    (map-set digital-content
      { content-id: content-id }
      {
        title: title,
        author-id: author-id,
        content-hash: content-hash,
        metadata-uri: metadata-uri,
        genre: genre,
        publication-date: block-height,
        isbn: isbn,
        license-type: license-type,
        price-per-access: price-per-access,
        total-copies: total-copies,
        available-copies: total-copies,
        royalty-percentage: royalty-percentage,
        is-public-domain: is-public-domain
      }
    )
    
    ;; Set IP rights
    (map-set intellectual-property-rights
      { content-id: content-id }
      {
        copyright-holder: tx-sender,
        copyright-date: block-height,
        licensing-terms: "Standard digital distribution license",
        commercial-use-allowed: (not is-public-domain),
        derivative-works-allowed: is-public-domain,
        attribution-required: true,
        expiration-date: none
      }
    )
    
    ;; Initialize authenticity record
    (map-set content-authenticity
      { content-id: content-id }
      {
        original-hash: content-hash,
        verification-signatures: (list),
        timestamp-proof: block-height,
        authenticity-score: u100,
        verified-by-peers: u0
      }
    )
    
    ;; Initialize analytics
    (map-set content-analytics
      { content-id: content-id }
      {
        total-downloads: u0,
        total-reads: u0,
        average-rating: u0,
        total-reviews: u0,
        revenue-generated: u0,
        last-accessed: block-height
      }
    )
    
    ;; Update author stats
    (map-set registered-authors
      { author-id: author-id }
      (merge author-data {
        total-works: (+ (get total-works author-data) u1)
      })
    )
    
    (var-set next-content-id (+ content-id u1))
    (var-set total-books-registered (+ (var-get total-books-registered) u1))
    (ok content-id)
  )
)

;; Create new version of content
(define-public (create-content-version
  (content-id uint)
  (version uint)
  (version-hash (buff 32))
  (changelog (string-ascii 500)))
  (let
    (
      (content-data (unwrap! (map-get? digital-content { content-id: content-id }) err-content-not-found))
      (author-lookup-data (unwrap! (map-get? author-lookup { author-address: tx-sender }) err-invalid-author))
      (author-id (get author-id author-lookup-data))
    )
    (asserts! (is-eq (get author-id content-data) author-id) err-unauthorized-access)
    
    ;; Mark previous version as not current
    (let
      (
        (current-version-key { content-id: content-id, version: (- version u1) })
      )
      (match (map-get? content-versions current-version-key)
        current-version-data
        (map-set content-versions
          current-version-key
          (merge current-version-data { is-current: false })
        )
        true ;; No previous version exists
      )
    )
    
    ;; Create new version
    (map-set content-versions
      { content-id: content-id, version: version }
      {
        version-hash: version-hash,
        changelog: changelog,
        release-date: block-height,
        is-current: true
      }
    )
    
    ;; Update content hash
    (map-set digital-content
      { content-id: content-id }
      (merge content-data { content-hash: version-hash })
    )
    
    (ok true)
  )
)

;; Verify content authenticity
(define-public (verify-content-authenticity
  (content-id uint)
  (verification-signature (buff 65)))
  (let
    (
      (auth-data (unwrap! (map-get? content-authenticity { content-id: content-id }) err-content-not-found))
      (current-signatures (get verification-signatures auth-data))
    )
    (asserts! (< (len current-signatures) u5) err-version-conflict)
    
    (map-set content-authenticity
      { content-id: content-id }
      (merge auth-data {
        verification-signatures: (unwrap-panic (as-max-len? (append current-signatures verification-signature) u5)),
        verified-by-peers: (+ (get verified-by-peers auth-data) u1),
        authenticity-score: (+ (get authenticity-score auth-data) u10)
      })
    )
    (ok true)
  )
)

;; Update content access (for analytics)
(define-public (record-content-access
  (content-id uint)
  (access-type (string-ascii 20)))
  (let
    (
      (analytics-data (unwrap! (map-get? content-analytics { content-id: content-id }) err-content-not-found))
    )
    (map-set content-analytics
      { content-id: content-id }
      (merge analytics-data {
        total-downloads: (if (is-eq access-type "download")
          (+ (get total-downloads analytics-data) u1)
          (get total-downloads analytics-data)
        ),
        total-reads: (if (is-eq access-type "read")
          (+ (get total-reads analytics-data) u1)
          (get total-reads analytics-data)
        ),
        last-accessed: block-height
      })
    )
    (ok true)
  )
)

;; Verify author (admin function)
(define-public (verify-author (author-id uint))
  (let
    (
      (author-data (unwrap! (map-get? registered-authors { author-id: author-id }) err-invalid-author))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set registered-authors
      { author-id: author-id }
      (merge author-data { verification-status: "verified" })
    )
    (ok true)
  )
)

;; Read-only Functions

;; Get content details
(define-read-only (get-content (content-id uint))
  (map-get? digital-content { content-id: content-id })
)

;; Get author details
(define-read-only (get-author (author-id uint))
  (map-get? registered-authors { author-id: author-id })
)

;; Get author by address
(define-read-only (get-author-by-address (author-address principal))
  (match (map-get? author-lookup { author-address: author-address })
    lookup-data
    (map-get? registered-authors { author-id: (get author-id lookup-data) })
    none
  )
)

;; Get IP rights
(define-read-only (get-ip-rights (content-id uint))
  (map-get? intellectual-property-rights { content-id: content-id })
)

;; Get content version
(define-read-only (get-content-version (content-id uint) (version uint))
  (map-get? content-versions { content-id: content-id, version: version })
)

;; Get content authenticity
(define-read-only (get-content-authenticity (content-id uint))
  (map-get? content-authenticity { content-id: content-id })
)

;; Get content analytics
(define-read-only (get-content-analytics (content-id uint))
  (map-get? content-analytics { content-id: content-id })
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  {
    total-books: (var-get total-books-registered),
    total-authors: (- (var-get next-author-id) u1),
    platform-fee: (var-get platform-fee-percentage)
  }
)

