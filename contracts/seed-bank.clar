;; Seed Bank Operations System
;; Genetic preservation platform with seed collection, storage monitoring, viability testing, and distribution

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INVALID-INPUT (err u102))
(define-constant ERR-INSUFFICIENT-QUANTITY (err u103))
(define-constant ERR-EXPIRED-SEED (err u104))

;; Data variables
(define-data-var bank-curator principal tx-sender)
(define-data-var next-accession-id uint u1)
(define-data-var next-test-id uint u1)

;; Storage conditions
(define-constant TEMP-FREEZER u1)   ;; -18C
(define-constant TEMP-COLD u2)      ;; 4C  
(define-constant TEMP-CONTROLLED u3) ;; 15C

;; Seed status
(define-constant STATUS-VIABLE u1)
(define-constant STATUS-LOW-VIABILITY u2)
(define-constant STATUS-NON-VIABLE u3)

;; Data maps
(define-map seed-accessions
  { accession-id: uint }
  {
    species-name: (string-ascii 100),
    variety: (string-ascii 50),
    collector: principal,
    collection-date: uint,
    origin-location: (string-ascii 200),
    quantity-stored: uint,
    storage-temp: uint,
    viability-status: uint,
    last-test-date: uint
  }
)

(define-map viability-tests
  { test-id: uint }
  {
    accession-id: uint,
    test-date: uint,
    germination-rate: uint,
    sample-size: uint,
    tester: principal,
    storage-recommendation: (string-ascii 200)
  }
)

(define-map seed-distributions
  { distribution-id: uint }
  {
    accession-id: uint,
    recipient: principal,
    quantity-distributed: uint,
    distribution-date: uint,
    purpose: (string-ascii 100),
    approved-by: principal
  }
)

(define-map storage-monitoring
  { monitor-id: { accession-id: uint, date: uint } }
  {
    temperature: uint,
    humidity: uint,
    condition-notes: (string-ascii 300),
    monitor: principal
  }
)

(define-map authorized-staff
  { staff: principal }
  { authorized: bool, role: (string-ascii 50) }
)

(define-map conservation-requests
  { request-id: uint }
  {
    species-name: (string-ascii 100),
    requestor: principal,
    priority-level: uint,
    request-date: uint,
    fulfilled: bool
  }
)

;; Public functions
(define-public (add-seed-accession (species-name (string-ascii 100)) (variety (string-ascii 50)) (origin-location (string-ascii 200)) (quantity-stored uint) (storage-temp uint))
  (let
    (
      (accession-id (var-get next-accession-id))
    )
    (asserts! (is-authorized-staff tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (> (len species-name) u0) ERR-INVALID-INPUT)
    (asserts! (<= storage-temp TEMP-CONTROLLED) ERR-INVALID-INPUT)
    (asserts! (>= storage-temp TEMP-FREEZER) ERR-INVALID-INPUT)
    (asserts! (> quantity-stored u0) ERR-INVALID-INPUT)
    
    ;; Create accession record
    (map-set seed-accessions
      { accession-id: accession-id }
      {
        species-name: species-name,
        variety: variety,
        collector: tx-sender,
        collection-date: stacks-block-height,
        origin-location: origin-location,
        quantity-stored: quantity-stored,
        storage-temp: storage-temp,
        viability-status: STATUS-VIABLE,
        last-test-date: stacks-block-height
      }
    )
    
    ;; Increment accession ID
    (var-set next-accession-id (+ accession-id u1))
    
    (ok accession-id)
  )
)

(define-public (conduct-viability-test (accession-id uint) (germination-rate uint) (sample-size uint) (storage-recommendation (string-ascii 200)))
  (let
    (
      (test-id (var-get next-test-id))
      (accession (unwrap! (map-get? seed-accessions { accession-id: accession-id }) ERR-NOT-FOUND))
      (viability-status 
        (if (>= germination-rate u85) STATUS-VIABLE
        (if (>= germination-rate u50) STATUS-LOW-VIABILITY
        STATUS-NON-VIABLE)))
    )
    (asserts! (is-authorized-staff tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (<= germination-rate u100) ERR-INVALID-INPUT)
    (asserts! (> sample-size u0) ERR-INVALID-INPUT)
    
    ;; Record viability test
    (map-set viability-tests
      { test-id: test-id }
      {
        accession-id: accession-id,
        test-date: stacks-block-height,
        germination-rate: germination-rate,
        sample-size: sample-size,
        tester: tx-sender,
        storage-recommendation: storage-recommendation
      }
    )
    
    ;; Update accession with test results
    (map-set seed-accessions
      { accession-id: accession-id }
      (merge accession {
        viability-status: viability-status,
        last-test-date: stacks-block-height
      })
    )
    
    ;; Increment test ID
    (var-set next-test-id (+ test-id u1))
    
    (ok test-id)
  )
)

(define-public (distribute-seeds (accession-id uint) (recipient principal) (quantity-distributed uint) (purpose (string-ascii 100)))
  (let
    (
      (accession (unwrap! (map-get? seed-accessions { accession-id: accession-id }) ERR-NOT-FOUND))
      (distribution-id (+ accession-id stacks-block-height)) ;; Simple ID generation
    )
    (asserts! (is-eq tx-sender (var-get bank-curator)) ERR-NOT-AUTHORIZED)
    (asserts! (>= (get quantity-stored accession) quantity-distributed) ERR-INSUFFICIENT-QUANTITY)
    (asserts! (is-eq (get viability-status accession) STATUS-VIABLE) ERR-EXPIRED-SEED)
    (asserts! (> quantity-distributed u0) ERR-INVALID-INPUT)
    
    ;; Record distribution
    (map-set seed-distributions
      { distribution-id: distribution-id }
      {
        accession-id: accession-id,
        recipient: recipient,
        quantity-distributed: quantity-distributed,
        distribution-date: stacks-block-height,
        purpose: purpose,
        approved-by: tx-sender
      }
    )
    
    ;; Update accession quantity
    (map-set seed-accessions
      { accession-id: accession-id }
      (merge accession {
        quantity-stored: (- (get quantity-stored accession) quantity-distributed)
      })
    )
    
    (ok distribution-id)
  )
)

(define-public (monitor-storage-conditions (accession-id uint) (temperature uint) (humidity uint) (condition-notes (string-ascii 300)))
  (let
    (
      (monitor-id { accession-id: accession-id, date: stacks-block-height })
      (accession (unwrap! (map-get? seed-accessions { accession-id: accession-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-authorized-staff tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (<= temperature u50) ERR-INVALID-INPUT)  ;; Max reasonable temp
    (asserts! (<= humidity u100) ERR-INVALID-INPUT)
    
    ;; Record monitoring data
    (map-set storage-monitoring
      { monitor-id: monitor-id }
      {
        temperature: temperature,
        humidity: humidity,
        condition-notes: condition-notes,
        monitor: tx-sender
      }
    )
    
    (ok true)
  )
)

(define-public (request-conservation (species-name (string-ascii 100)) (priority-level uint))
  (let
    (
      (request-id (+ (var-get next-accession-id) stacks-block-height))
    )
    (asserts! (> (len species-name) u0) ERR-INVALID-INPUT)
    (asserts! (<= priority-level u5) ERR-INVALID-INPUT)
    (asserts! (>= priority-level u1) ERR-INVALID-INPUT)
    
    ;; Create conservation request
    (map-set conservation-requests
      { request-id: request-id }
      {
        species-name: species-name,
        requestor: tx-sender,
        priority-level: priority-level,
        request-date: stacks-block-height,
        fulfilled: false
      }
    )
    
    (ok request-id)
  )
)

(define-public (fulfill-conservation-request (request-id uint) (accession-id uint))
  (let
    (
      (request (unwrap! (map-get? conservation-requests { request-id: request-id }) ERR-NOT-FOUND))
      (accession (unwrap! (map-get? seed-accessions { accession-id: accession-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (var-get bank-curator)) ERR-NOT-AUTHORIZED)
    (asserts! (not (get fulfilled request)) ERR-INVALID-INPUT)
    
    ;; Mark request as fulfilled
    (map-set conservation-requests
      { request-id: request-id }
      (merge request { fulfilled: true })
    )
    
    (ok true)
  )
)

(define-public (authorize-staff (staff principal) (role (string-ascii 50)))
  (begin
    (asserts! (is-eq tx-sender (var-get bank-curator)) ERR-NOT-AUTHORIZED)
    (map-set authorized-staff
      { staff: staff }
      { authorized: true, role: role }
    )
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-accession (accession-id uint))
  (map-get? seed-accessions { accession-id: accession-id })
)

(define-read-only (get-viability-test (test-id uint))
  (map-get? viability-tests { test-id: test-id })
)

(define-read-only (get-distribution (distribution-id uint))
  (map-get? seed-distributions { distribution-id: distribution-id })
)

(define-read-only (get-storage-monitoring (accession-id uint) (date uint))
  (map-get? storage-monitoring { monitor-id: { accession-id: accession-id, date: date } })
)

(define-read-only (get-conservation-request (request-id uint))
  (map-get? conservation-requests { request-id: request-id })
)

(define-read-only (is-authorized-staff (user principal))
  (match (map-get? authorized-staff { staff: user })
    some-auth (get authorized some-auth)
    false
  )
)

(define-read-only (is-seed-viable (accession-id uint))
  (match (map-get? seed-accessions { accession-id: accession-id })
    some-accession (is-eq (get viability-status some-accession) STATUS-VIABLE)
    false
  )
)

(define-read-only (get-available-quantity (accession-id uint))
  (match (map-get? seed-accessions { accession-id: accession-id })
    some-accession (get quantity-stored some-accession)
    u0
  )
)
