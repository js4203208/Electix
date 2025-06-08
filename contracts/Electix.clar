(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_ELECTION_NOT_FOUND (err u101))
(define-constant ERR_ELECTION_NOT_ACTIVE (err u102))
(define-constant ERR_ALREADY_VOTED (err u103))
(define-constant ERR_INVALID_CANDIDATE (err u104))
(define-constant ERR_ELECTION_ENDED (err u105))
(define-constant ERR_ELECTION_NOT_ENDED (err u106))
(define-constant ERR_NOT_REGISTERED (err u107))

(define-data-var election-counter uint u0)

(define-map elections
  { election-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    start-block: uint,
    end-block: uint,
    creator: principal,
    is-active: bool,
    total-votes: uint
  }
)

(define-map candidates
  { election-id: uint, candidate-id: uint }
  {
    name: (string-ascii 50),
    description: (string-ascii 200),
    vote-count: uint
  }
)

(define-map candidate-counter
  { election-id: uint }
  { count: uint }
)

(define-map voters
  { election-id: uint, voter: principal }
  {
    has-voted: bool,
    voted-for: uint,
    vote-block: uint
  }
)

(define-map registered-voters
  { election-id: uint, voter: principal }
  { is-registered: bool }
)

(define-public (create-election (title (string-ascii 100)) (description (string-ascii 500)) (duration-blocks uint))
  (let
    (
      (election-id (+ (var-get election-counter) u1))
      (start-block stacks-block-height)
      (end-block (+ stacks-block-height duration-blocks))
    )
    (map-set elections
      { election-id: election-id }
      {
        title: title,
        description: description,
        start-block: start-block,
        end-block: end-block,
        creator: tx-sender,
        is-active: true,
        total-votes: u0
      }
    )
    (map-set candidate-counter
      { election-id: election-id }
      { count: u0 }
    )
    (var-set election-counter election-id)
    (ok election-id)
  )
)

(define-public (add-candidate (election-id uint) (name (string-ascii 50)) (description (string-ascii 200)))
  (let
    (
      (election (unwrap! (map-get? elections { election-id: election-id }) ERR_ELECTION_NOT_FOUND))
      (current-count (default-to u0 (get count (map-get? candidate-counter { election-id: election-id }))))
      (candidate-id (+ current-count u1))
    )
    (asserts! (is-eq (get creator election) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (get is-active election) ERR_ELECTION_NOT_ACTIVE)
    (asserts! (< stacks-block-height (get start-block election)) ERR_ELECTION_NOT_ACTIVE)
    
    (map-set candidates
      { election-id: election-id, candidate-id: candidate-id }
      {
        name: name,
        description: description,
        vote-count: u0
      }
    )
    (map-set candidate-counter
      { election-id: election-id }
      { count: candidate-id }
    )
    (ok candidate-id)
  )
)

(define-public (register-voter (election-id uint) (voter principal))
  (let
    (
      (election (unwrap! (map-get? elections { election-id: election-id }) ERR_ELECTION_NOT_FOUND))
    )
    (asserts! (is-eq (get creator election) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (get is-active election) ERR_ELECTION_NOT_ACTIVE)
    
    (map-set registered-voters
      { election-id: election-id, voter: voter }
      { is-registered: true }
    )
    (ok true)
  )
)

(define-public (cast-vote (election-id uint) (candidate-id uint))
  (let
    (
      (election (unwrap! (map-get? elections { election-id: election-id }) ERR_ELECTION_NOT_FOUND))
      (voter-record (map-get? voters { election-id: election-id, voter: tx-sender }))
      (candidate (unwrap! (map-get? candidates { election-id: election-id, candidate-id: candidate-id }) ERR_INVALID_CANDIDATE))
      (registration (map-get? registered-voters { election-id: election-id, voter: tx-sender }))
    )
    (asserts! (get is-active election) ERR_ELECTION_NOT_ACTIVE)
    (asserts! (>= stacks-block-height (get start-block election)) ERR_ELECTION_NOT_ACTIVE)
    (asserts! (< stacks-block-height (get end-block election)) ERR_ELECTION_ENDED)
    (asserts! (default-to false (get is-registered registration)) ERR_NOT_REGISTERED)
    (asserts! (not (default-to false (get has-voted voter-record))) ERR_ALREADY_VOTED)
    
    (map-set voters
      { election-id: election-id, voter: tx-sender }
      {
        has-voted: true,
        voted-for: candidate-id,
        vote-block: stacks-block-height
      }
    )
    
    (map-set candidates
      { election-id: election-id, candidate-id: candidate-id }
      {
        name: (get name candidate),
        description: (get description candidate),
        vote-count: (+ (get vote-count candidate) u1)
      }
    )
    
    (map-set elections
      { election-id: election-id }
      {
        title: (get title election),
        description: (get description election),
        start-block: (get start-block election),
        end-block: (get end-block election),
        creator: (get creator election),
        is-active: (get is-active election),
        total-votes: (+ (get total-votes election) u1)
      }
    )
    (ok true)
  )
)

(define-public (end-election (election-id uint))
  (let
    (
      (election (unwrap! (map-get? elections { election-id: election-id }) ERR_ELECTION_NOT_FOUND))
    )
    (asserts! (is-eq (get creator election) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (get is-active election) ERR_ELECTION_NOT_ACTIVE)
    (asserts! (>= stacks-block-height (get end-block election)) ERR_ELECTION_NOT_ENDED)
    
    (map-set elections
      { election-id: election-id }
      {
        title: (get title election),
        description: (get description election),
        start-block: (get start-block election),
        end-block: (get end-block election),
        creator: (get creator election),
        is-active: false,
        total-votes: (get total-votes election)
      }
    )
    (ok true)
  )
)

(define-read-only (get-election (election-id uint))
  (map-get? elections { election-id: election-id })
)

(define-read-only (get-candidate (election-id uint) (candidate-id uint))
  (map-get? candidates { election-id: election-id, candidate-id: candidate-id })
)

(define-read-only (get-voter-status (election-id uint) (voter principal))
  (map-get? voters { election-id: election-id, voter: voter })
)

(define-read-only (is-voter-registered (election-id uint) (voter principal))
  (default-to false (get is-registered (map-get? registered-voters { election-id: election-id, voter: voter })))
)

(define-read-only (get-candidate-count (election-id uint))
  (default-to u0 (get count (map-get? candidate-counter { election-id: election-id })))
)

(define-read-only (get-election-count)
  (var-get election-counter)
)

(define-read-only (is-election-active (election-id uint))
  (match (map-get? elections { election-id: election-id })
    election (and 
               (get is-active election)
               (>= stacks-block-height (get start-block election))
               (< stacks-block-height (get end-block election)))
    false
  )
)

(define-read-only (get-election-results (election-id uint))
  (let
    (
      (election (unwrap! (map-get? elections { election-id: election-id }) (err "Election not found")))
      (candidate-count (get-candidate-count election-id))
    )
    (asserts! (not (get is-active election)) (err "Election still active"))
    (ok {
      election: election,
      candidate-count: candidate-count
    })
  )
)