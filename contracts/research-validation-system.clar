;; title: research-validation-system
;; version: 1.0.0
;; summary: Decentralized peer review and research validation system

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_REVIEWED (err u102))

(define-constant STATUS_SUBMITTED u1)
(define-constant STATUS_UNDER_REVIEW u2)
(define-constant STATUS_ACCEPTED u3)
(define-constant STATUS_REJECTED u4)

(define-data-var total-researchers uint u0)
(define-data-var total-papers uint u0)
(define-data-var total-reviews uint u0)

(define-map researchers
  principal
  {
    name: (string-ascii 100),
    institution: (string-ascii 100),
    field: (string-ascii 50),
    papers-published: uint,
    reviews-completed: uint,
    h-index: uint,
    reputation-score: uint
  }
)

(define-map research-papers
  uint
  {
    paper-id: uint,
    author: principal,
    title: (string-ascii 200),
    abstract-hash: (buff 32),
    field: (string-ascii 50),
    submitted-at: uint,
    status: uint,
    peer-reviews: uint,
    citations: uint,
    open-access: bool
  }
)

(define-map peer-reviews
  { paper-id: uint, reviewer: principal }
  {
    reviewed-at: uint,
    recommendation: (string-ascii 50),
    comments-hash: (buff 32),
    methodology-score: uint,
    originality-score: uint,
    significance-score: uint
  }
)

(define-map citations
  { citing-paper: uint, cited-paper: uint }
  {
    cited-at: uint,
    citation-context: (string-ascii 200)
  }
)

(define-public (register-researcher
    (name (string-ascii 100))
    (institution (string-ascii 100))
    (field (string-ascii 50))
  )
  (let ((researcher tx-sender))
    (map-set researchers researcher {
      name: name,
      institution: institution,
      field: field,
      papers-published: u0,
      reviews-completed: u0,
      h-index: u0,
      reputation-score: u50
    })
    (var-set total-researchers (+ (var-get total-researchers) u1))
    (ok true)
  )
)

(define-public (submit-paper
    (title (string-ascii 200))
    (abstract-hash (buff 32))
    (field (string-ascii 50))
    (open-access bool)
  )
  (let
    ((author tx-sender)
     (paper-id (+ (var-get total-papers) u1)))
    (map-set research-papers paper-id {
      paper-id: paper-id,
      author: author,
      title: title,
      abstract-hash: abstract-hash,
      field: field,
      submitted-at: burn-block-height,
      status: STATUS_SUBMITTED,
      peer-reviews: u0,
      citations: u0,
      open-access: open-access
    })
    (var-set total-papers paper-id)
    (ok paper-id)
  )
)

(define-public (submit-review
    (paper-id uint)
    (recommendation (string-ascii 50))
    (comments-hash (buff 32))
    (methodology-score uint)
    (originality-score uint)
    (significance-score uint)
  )
  (let
    ((reviewer tx-sender)
     (paper (unwrap! (map-get? research-papers paper-id) ERR_NOT_FOUND))
     (reviewer-data (unwrap! (map-get? researchers reviewer) ERR_UNAUTHORIZED)))
    
    (map-set peer-reviews { paper-id: paper-id, reviewer: reviewer } {
      reviewed-at: burn-block-height,
      recommendation: recommendation,
      comments-hash: comments-hash,
      methodology-score: methodology-score,
      originality-score: originality-score,
      significance-score: significance-score
    })
    
    (map-set research-papers paper-id
      (merge paper {
        peer-reviews: (+ (get peer-reviews paper) u1),
        status: STATUS_UNDER_REVIEW
      }))
    
    (map-set researchers reviewer
      (merge reviewer-data {
        reviews-completed: (+ (get reviews-completed reviewer-data) u1)
      }))
    
    (var-set total-reviews (+ (var-get total-reviews) u1))
    (ok true)
  )
)

(define-public (publish-paper (paper-id uint))
  (let
    ((paper (unwrap! (map-get? research-papers paper-id) ERR_NOT_FOUND))
     (author (get author paper))
     (author-data (unwrap! (map-get? researchers author) ERR_NOT_FOUND)))
    
    (asserts! (is-eq tx-sender author) ERR_UNAUTHORIZED)
    (asserts! (>= (get peer-reviews paper) u2) ERR_UNAUTHORIZED)
    
    (map-set research-papers paper-id
      (merge paper { status: STATUS_ACCEPTED }))
    
    (map-set researchers author
      (merge author-data {
        papers-published: (+ (get papers-published author-data) u1)
      }))
    
    (ok true)
  )
)

(define-public (cite-paper
    (citing-paper uint)
    (cited-paper uint)
    (citation-context (string-ascii 200))
  )
  (let
    ((citing (unwrap! (map-get? research-papers citing-paper) ERR_NOT_FOUND))
     (cited (unwrap! (map-get? research-papers cited-paper) ERR_NOT_FOUND)))
    
    (map-set citations { citing-paper: citing-paper, cited-paper: cited-paper } {
      cited-at: burn-block-height,
      citation-context: citation-context
    })
    
    (map-set research-papers cited-paper
      (merge cited {
        citations: (+ (get citations cited) u1)
      }))
    
    (ok true)
  )
)

(define-read-only (get-researcher (researcher principal))
  (ok (map-get? researchers researcher))
)

(define-read-only (get-paper (paper-id uint))
  (ok (map-get? research-papers paper-id))
)

(define-read-only (get-review (paper-id uint) (reviewer principal))
  (ok (map-get? peer-reviews { paper-id: paper-id, reviewer: reviewer }))
)

(define-read-only (get-citation (citing-paper uint) (cited-paper uint))
  (ok (map-get? citations { citing-paper: citing-paper, cited-paper: cited-paper }))
)

(define-read-only (get-statistics)
  (ok {
    total-researchers: (var-get total-researchers),
    total-papers: (var-get total-papers),
    total-reviews: (var-get total-reviews)
  })
)
