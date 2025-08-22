;; Book Rental System
;; Student textbook sharing with semester-long loans

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-book-unavailable (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-condition (err u105))

;; Book conditions: 1=excellent, 2=good, 3=fair, 4=poor
(define-data-var book-counter uint u0)

(define-map books
  { book-id: uint }
  {
    title: (string-ascii 100),
    author: (string-ascii 50),
    isbn: (string-ascii 20),
    condition: uint,
    available: bool,
    owner: principal
  })

(define-map rentals
  { book-id: uint }
  {
    renter: principal,
    rental-start: uint,
    rental-end: uint,
    returned: bool
  })

(define-map late-fees
  { renter: principal }
  { amount: uint })

;; Add a book to the system
(define-public (add-book (title (string-ascii 100)) (author (string-ascii 50)) (isbn (string-ascii 20)) (condition uint))
  (let ((book-id (+ (var-get book-counter) u1)))
    (asserts! (<= condition u4) err-invalid-condition)
    (asserts! (>= condition u1) err-invalid-condition)
    (map-set books
      { book-id: book-id }
      {
        title: title,
        author: author,
        isbn: isbn,
        condition: condition,
        available: true,
        owner: tx-sender
      })
    (var-set book-counter book-id)
    (ok book-id)))

;; Rent a book (semester = ~120 days)
(define-public (rent-book (book-id uint))
  (let ((book (unwrap! (map-get? books { book-id: book-id }) err-not-found)))
    (asserts! (get available book) err-book-unavailable)
    (map-set books
      { book-id: book-id }
      (merge book { available: false }))
    (map-set rentals
      { book-id: book-id }
      {
        renter: tx-sender,
        rental-start: stacks-block-height,
        rental-end: (+ stacks-block-height u17280), ;; ~120 days
        returned: false
      })
    (ok true)))

;; Return a book and calculate late fees
(define-public (return-book (book-id uint) (new-condition uint))
  (let ((rental (unwrap! (map-get? rentals { book-id: book-id }) err-not-found))
        (book (unwrap! (map-get? books { book-id: book-id }) err-not-found)))
    (asserts! (is-eq (get renter rental) tx-sender) err-unauthorized)
    (asserts! (not (get returned rental)) err-not-found)
    (asserts! (<= new-condition u4) err-invalid-condition)
    (asserts! (>= new-condition u1) err-invalid-condition)

    ;; Calculate late fee: 1 STX per day late
    (if (> stacks-block-height (get rental-end rental))
        (let ((days-late (- stacks-block-height (get rental-end rental)))
              (current-fees (default-to u0 (get amount (map-get? late-fees { renter: tx-sender })))))
          (map-set late-fees
            { renter: tx-sender }
            { amount: (+ current-fees days-late) }))
        true)

    ;; Update book status
    (map-set books
      { book-id: book-id }
      (merge book { available: true, condition: new-condition }))
    (map-set rentals
      { book-id: book-id }
      (merge rental { returned: true }))
    (ok true)))

;; Pay late fees
(define-public (pay-late-fees)
  (let ((fees (unwrap! (map-get? late-fees { renter: tx-sender }) err-not-found)))
    (try! (stx-transfer? (* (get amount fees) u1000000) tx-sender contract-owner))
    (map-delete late-fees { renter: tx-sender })
    (ok true)))

;; Read-only functions
(define-read-only (get-book (book-id uint))
  (map-get? books { book-id: book-id }))

(define-read-only (get-rental (book-id uint))
  (map-get? rentals { book-id: book-id }))

(define-read-only (get-late-fees (renter principal))
  (default-to u0 (get amount (map-get? late-fees { renter: renter }))))

(define-read-only (get-book-count)
  (var-get book-counter))
