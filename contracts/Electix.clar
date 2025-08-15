(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_ELECTION_NOT_FOUND (err u101))
(define-constant ERR_ELECTION_NOT_ACTIVE (err u102))
(define-constant ERR_ALREADY_VOTED (err u103))
(define-constant ERR_INVALID_CANDIDATE (err u104))
(define-constant ERR_ELECTION_ENDED (err u105))
(define-constant ERR_ELECTION_NOT_ENDED (err u106))
(define-constant ERR_NOT_REGISTERED (err u107))
(define-constant ERR_INVALID_DELEGATE (err u108))
(define-constant ERR_DELEGATE_NOT_REGISTERED (err u109))
(define-constant ERR_SELF_DELEGATION (err u110))
(define-constant ERR_CIRCULAR_DELEGATION (err u111))
(define-constant ERR_DELEGATION_LIMIT_EXCEEDED (err u112))
(define-constant ERR_DELEGATION_NOT_FOUND (err u113))
(define-constant ERR_CANNOT_DELEGATE_AFTER_VOTING (err u114))
(define-constant ERR_ANALYTICS_NOT_ENABLED (err u115))
(define-constant ERR_INVALID_TIME_WINDOW (err u116))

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

(define-map delegations
  { election-id: uint, delegator: principal }
  {
    delegate: principal,
    is-active: bool,
    delegation-block: uint,
    delegation-power: uint
  }
)

(define-map delegation-chains
  { election-id: uint, voter: principal }
  {
    final-delegate: principal,
    chain-length: uint,
    total-power: uint
  }
)

(define-map delegate-power
  { election-id: uint, delegate: principal }
  {
    received-power: uint,
    delegator-count: uint
  }
)

;; Analytics data maps
(define-map election-analytics
  { election-id: uint }
  {
    analytics-enabled: bool,
    first-vote-block: uint,
    last-vote-block: uint,
    total-registered-voters: uint,
    peak-voting-velocity: uint,
    average-voting-velocity: uint
  }
)

(define-map voting-velocity-windows
  { election-id: uint, window-start: uint }
  {
    votes-in-window: uint,
    window-end: uint,
    velocity-rate: uint
  }
)

(define-map hourly-voting-stats
  { election-id: uint, hour-block: uint }
  {
    votes-count: uint,
    unique-voters: uint,
    delegation-count: uint,
    participation-rate: uint
  }
)

(define-map candidate-analytics
  { election-id: uint, candidate-id: uint }
  {
    vote-momentum: uint,
    peak-support-block: uint,
    vote-velocity: uint,
    support-trend: int
  }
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
    
    ;; Initialize analytics for this election
    (map-set election-analytics
      { election-id: election-id }
      {
        analytics-enabled: true,
        first-vote-block: u0,
        last-vote-block: u0,
        total-registered-voters: u0,
        peak-voting-velocity: u0,
        average-voting-velocity: u0
      }
    )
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
    
    ;; Update total registered voters count
    (let
      (
        (analytics (unwrap! (map-get? election-analytics { election-id: election-id }) (ok true)))
      )
      (map-set election-analytics
        { election-id: election-id }
        {
          analytics-enabled: (get analytics-enabled analytics),
          first-vote-block: (get first-vote-block analytics),
          last-vote-block: (get last-vote-block analytics),
          total-registered-voters: (+ (get total-registered-voters analytics) u1),
          peak-voting-velocity: (get peak-voting-velocity analytics),
          average-voting-velocity: (get average-voting-velocity analytics)
        }
      )
    )
    (ok true)
  )
)

(define-public (delegate-vote (election-id uint) (delegate principal))
  (let
    (
      (election (unwrap! (map-get? elections { election-id: election-id }) ERR_ELECTION_NOT_FOUND))
      (delegator-registration (map-get? registered-voters { election-id: election-id, voter: tx-sender }))
      (delegate-registration (map-get? registered-voters { election-id: election-id, voter: delegate }))
      (voter-record (map-get? voters { election-id: election-id, voter: tx-sender }))
      (existing-delegation (map-get? delegations { election-id: election-id, delegator: tx-sender }))
      (delegation-power u1)
    )
    (asserts! (get is-active election) ERR_ELECTION_NOT_ACTIVE)
    (asserts! (>= stacks-block-height (get start-block election)) ERR_ELECTION_NOT_ACTIVE)
    (asserts! (< stacks-block-height (get end-block election)) ERR_ELECTION_ENDED)
    (asserts! (default-to false (get is-registered delegator-registration)) ERR_NOT_REGISTERED)
    (asserts! (default-to false (get is-registered delegate-registration)) ERR_DELEGATE_NOT_REGISTERED)
    (asserts! (not (is-eq tx-sender delegate)) ERR_SELF_DELEGATION)
    (asserts! (not (default-to false (get has-voted voter-record))) ERR_CANNOT_DELEGATE_AFTER_VOTING)
    (asserts! (not (has-circular-delegation election-id tx-sender delegate)) ERR_CIRCULAR_DELEGATION)
    
    (match existing-delegation
      old-delegation
      (begin
        (let
          (
            (old-delegate (get delegate old-delegation))
            (old-power (get delegation-power old-delegation))
            (old-delegate-power (default-to {received-power: u0, delegator-count: u0} 
              (map-get? delegate-power { election-id: election-id, delegate: old-delegate })))
          )
          (map-set delegate-power
            { election-id: election-id, delegate: old-delegate }
            {
              received-power: (- (get received-power old-delegate-power) old-power),
              delegator-count: (- (get delegator-count old-delegate-power) u1)
            }
          )
        )
      )
      true
    )
    
    (map-set delegations
      { election-id: election-id, delegator: tx-sender }
      {
        delegate: delegate,
        is-active: true,
        delegation-block: stacks-block-height,
        delegation-power: delegation-power
      }
    )
    
    (let
      (
        (delegate-power-record (default-to {received-power: u0, delegator-count: u0} 
          (map-get? delegate-power { election-id: election-id, delegate: delegate })))
      )
      (map-set delegate-power
        { election-id: election-id, delegate: delegate }
        {
          received-power: (+ (get received-power delegate-power-record) delegation-power),
          delegator-count: (+ (get delegator-count delegate-power-record) u1)
        }
      )
    )
    
    (map-set delegation-chains
      { election-id: election-id, voter: tx-sender }
      {
        final-delegate: delegate,
        chain-length: u1,
        total-power: delegation-power
      }
    )
    (ok true)
  )
)

(define-public (revoke-delegation (election-id uint))
  (let
    (
      (election (unwrap! (map-get? elections { election-id: election-id }) ERR_ELECTION_NOT_FOUND))
      (delegation (unwrap! (map-get? delegations { election-id: election-id, delegator: tx-sender }) ERR_DELEGATION_NOT_FOUND))
      (voter-record (map-get? voters { election-id: election-id, voter: tx-sender }))
    )
    (asserts! (get is-active election) ERR_ELECTION_NOT_ACTIVE)
    (asserts! (< stacks-block-height (get end-block election)) ERR_ELECTION_ENDED)
    (asserts! (not (default-to false (get has-voted voter-record))) ERR_CANNOT_DELEGATE_AFTER_VOTING)
    (asserts! (get is-active delegation) ERR_DELEGATION_NOT_FOUND)
    
    (let
      (
        (delegate (get delegate delegation))
        (delegation-power (get delegation-power delegation))
        (delegate-power-record (default-to {received-power: u0, delegator-count: u0} 
          (map-get? delegate-power { election-id: election-id, delegate: delegate })))
      )
      (map-set delegate-power
        { election-id: election-id, delegate: delegate }
        {
          received-power: (- (get received-power delegate-power-record) delegation-power),
          delegator-count: (- (get delegator-count delegate-power-record) u1)
        }
      )
    )
    
    (map-set delegations
      { election-id: election-id, delegator: tx-sender }
      {
        delegate: (get delegate delegation),
        is-active: false,
        delegation-block: (get delegation-block delegation),
        delegation-power: (get delegation-power delegation)
      }
    )
    
    (map-delete delegation-chains { election-id: election-id, voter: tx-sender })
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
      (total-voting-power (get-total-voting-power election-id tx-sender))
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
        vote-count: (+ (get vote-count candidate) total-voting-power)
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
        total-votes: (+ (get total-votes election) total-voting-power)
      }
    )
    
    ;; Update analytics with vote information
    (update-vote-analytics election-id candidate-id total-voting-power)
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

(define-private (has-circular-delegation (election-id uint) (delegator principal) (new-delegate principal))
  (let
    (
      (step1 (check-delegation-step election-id new-delegate delegator))
      (step2 (if step1 true (check-delegation-step election-id (get-next-delegate election-id new-delegate) delegator)))
      (step3 (if step2 true (check-delegation-step election-id (get-next-delegate election-id (get-next-delegate election-id new-delegate)) delegator)))
      (step4 (if step3 true (check-delegation-step election-id (get-next-delegate election-id (get-next-delegate election-id (get-next-delegate election-id new-delegate))) delegator)))
      (step5 (if step4 true (check-delegation-step election-id (get-next-delegate election-id (get-next-delegate election-id (get-next-delegate election-id (get-next-delegate election-id new-delegate)))) delegator)))
    )
    (or step1 (or step2 (or step3 (or step4 step5))))
  )
)

(define-private (check-delegation-step (election-id uint) (current-delegate principal) (target principal))
  (is-eq current-delegate target)
)

(define-private (get-next-delegate (election-id uint) (voter principal))
  (let
    (
      (delegation (map-get? delegations { election-id: election-id, delegator: voter }))
    )
    (match delegation
      del
      (if (get is-active del)
        (get delegate del)
        voter
      )
      voter
    )
  )
)

(define-read-only (get-voter-power (election-id uint) (voter principal))
  (let
    (
      (delegation (map-get? delegations { election-id: election-id, delegator: voter }))
    )
    (match delegation
      del
      (if (get is-active del)
        u0
        u1
      )
      u1
    )
  )
)

(define-read-only (get-total-voting-power (election-id uint) (voter principal))
  (let
    (
      (base-power (get-voter-power election-id voter))
      (delegated-power (default-to u0 (get received-power (map-get? delegate-power { election-id: election-id, delegate: voter }))))
    )
    (+ base-power delegated-power)
  )
)

(define-read-only (get-delegation-info (election-id uint) (delegator principal))
  (map-get? delegations { election-id: election-id, delegator: delegator })
)

(define-read-only (get-delegate-power-info (election-id uint) (delegate principal))
  (map-get? delegate-power { election-id: election-id, delegate: delegate })
)

(define-read-only (get-delegation-chain-info (election-id uint) (voter principal))
  (map-get? delegation-chains { election-id: election-id, voter: voter })
)

;; Analytics Functions
(define-private (update-vote-analytics (election-id uint) (candidate-id uint) (voting-power uint))
  (let
    (
      (current-analytics (default-to 
        {analytics-enabled: true, first-vote-block: u0, last-vote-block: u0, total-registered-voters: u0, peak-voting-velocity: u0, average-voting-velocity: u0}
        (map-get? election-analytics { election-id: election-id })))
      (current-block stacks-block-height)
      (first-vote (get first-vote-block current-analytics))
      (hour-block (/ current-block u6))
    )
    ;; Update main election analytics
    (map-set election-analytics
      { election-id: election-id }
      {
        analytics-enabled: (get analytics-enabled current-analytics),
        first-vote-block: (if (is-eq first-vote u0) current-block first-vote),
        last-vote-block: current-block,
        total-registered-voters: (get total-registered-voters current-analytics),
        peak-voting-velocity: (get peak-voting-velocity current-analytics),
        average-voting-velocity: (calculate-average-velocity election-id)
      }
    )
    
    ;; Update hourly stats
    (update-hourly-stats election-id hour-block voting-power)
    
    ;; Update candidate analytics
    (update-candidate-analytics election-id candidate-id voting-power)
    
    ;; Update velocity windows
    (update-velocity-window election-id current-block voting-power)
    true
  )
)

(define-private (update-hourly-stats (election-id uint) (hour-block uint) (voting-power uint))
  (let
    (
      (current-stats (default-to 
        {votes-count: u0, unique-voters: u0, delegation-count: u0, participation-rate: u0}
        (map-get? hourly-voting-stats { election-id: election-id, hour-block: hour-block })))
      (analytics (default-to 
        {analytics-enabled: true, first-vote-block: u0, last-vote-block: u0, total-registered-voters: u0, peak-voting-velocity: u0, average-voting-velocity: u0}
        (map-get? election-analytics { election-id: election-id })))
      (total-registered (get total-registered-voters analytics))
    )
    (map-set hourly-voting-stats
      { election-id: election-id, hour-block: hour-block }
      {
        votes-count: (+ (get votes-count current-stats) voting-power),
        unique-voters: (+ (get unique-voters current-stats) u1),
        delegation-count: (get delegation-count current-stats),
        participation-rate: (if (> total-registered u0) 
                              (/ (* (+ (get unique-voters current-stats) u1) u100) total-registered) 
                              u0)
      }
    )
    true
  )
)

(define-private (update-candidate-analytics (election-id uint) (candidate-id uint) (voting-power uint))
  (let
    (
      (current-analytics (default-to 
        {vote-momentum: u0, peak-support-block: u0, vote-velocity: u0, support-trend: 0}
        (map-get? candidate-analytics { election-id: election-id, candidate-id: candidate-id })))
      (current-block stacks-block-height)
      (new-momentum (+ (get vote-momentum current-analytics) voting-power))
    )
    (map-set candidate-analytics
      { election-id: election-id, candidate-id: candidate-id }
      {
        vote-momentum: new-momentum,
        peak-support-block: current-block,
        vote-velocity: (calculate-candidate-velocity election-id candidate-id),
        support-trend: (calculate-support-trend election-id candidate-id)
      }
    )
    true
  )
)

(define-private (update-velocity-window (election-id uint) (current-block uint) (voting-power uint))
  (let
    (
      (window-start (- current-block (mod current-block u50)))
      (window-end (+ window-start u49))
      (current-window (default-to 
        {votes-in-window: u0, window-end: window-end, velocity-rate: u0}
        (map-get? voting-velocity-windows { election-id: election-id, window-start: window-start })))
      (new-votes (+ (get votes-in-window current-window) voting-power))
    )
    (map-set voting-velocity-windows
      { election-id: election-id, window-start: window-start }
      {
        votes-in-window: new-votes,
        window-end: window-end,
        velocity-rate: (/ new-votes u50)
      }
    )
    true
  )
)

(define-private (calculate-average-velocity (election-id uint))
  (let
    (
      (analytics (unwrap! (map-get? election-analytics { election-id: election-id }) u0))
      (first-block (get first-vote-block analytics))
      (last-block (get last-vote-block analytics))
      (election-data (unwrap! (map-get? elections { election-id: election-id }) u0))
      (total-votes (get total-votes election-data))
    )
    (if (and (> last-block first-block) (> total-votes u0))
      (/ total-votes (- last-block first-block))
      u0)
  )
)

(define-private (calculate-candidate-velocity (election-id uint) (candidate-id uint))
  (let
    (
      (candidate (unwrap! (map-get? candidates { election-id: election-id, candidate-id: candidate-id }) u0))
      (analytics (unwrap! (map-get? election-analytics { election-id: election-id }) u0))
      (first-block (get first-vote-block analytics))
      (last-block (get last-vote-block analytics))
      (vote-count (get vote-count candidate))
    )
    (if (and (> last-block first-block) (> vote-count u0))
      (/ vote-count (- last-block first-block))
      u0)
  )
)

(define-private (calculate-support-trend (election-id uint) (candidate-id uint))
  (let
    (
      (candidate (unwrap! (map-get? candidates { election-id: election-id, candidate-id: candidate-id }) 0))
      (election-data (unwrap! (map-get? elections { election-id: election-id }) 0))
      (candidate-votes (get vote-count candidate))
      (total-votes (get total-votes election-data))
    )
    (if (> total-votes u0)
      (to-int (/ (* candidate-votes u100) total-votes))
      0)
  )
)

;; Public Analytics Functions
(define-public (enable-analytics (election-id uint))
  (let
    (
      (election (unwrap! (map-get? elections { election-id: election-id }) ERR_ELECTION_NOT_FOUND))
      (analytics (unwrap! (map-get? election-analytics { election-id: election-id }) ERR_ANALYTICS_NOT_ENABLED))
    )
    (asserts! (is-eq (get creator election) tx-sender) ERR_NOT_AUTHORIZED)
    
    (map-set election-analytics
      { election-id: election-id }
      {
        analytics-enabled: true,
        first-vote-block: (get first-vote-block analytics),
        last-vote-block: (get last-vote-block analytics),
        total-registered-voters: (get total-registered-voters analytics),
        peak-voting-velocity: (get peak-voting-velocity analytics),
        average-voting-velocity: (get average-voting-velocity analytics)
      }
    )
    (ok true)
  )
)

(define-public (disable-analytics (election-id uint))
  (let
    (
      (election (unwrap! (map-get? elections { election-id: election-id }) ERR_ELECTION_NOT_FOUND))
      (analytics (unwrap! (map-get? election-analytics { election-id: election-id }) ERR_ANALYTICS_NOT_ENABLED))
    )
    (asserts! (is-eq (get creator election) tx-sender) ERR_NOT_AUTHORIZED)
    
    (map-set election-analytics
      { election-id: election-id }
      {
        analytics-enabled: false,
        first-vote-block: (get first-vote-block analytics),
        last-vote-block: (get last-vote-block analytics),
        total-registered-voters: (get total-registered-voters analytics),
        peak-voting-velocity: (get peak-voting-velocity analytics),
        average-voting-velocity: (get average-voting-velocity analytics)
      }
    )
    (ok true)
  )
)

;; Analytics Read Functions
(define-read-only (get-election-analytics (election-id uint))
  (map-get? election-analytics { election-id: election-id })
)

(define-read-only (get-voting-velocity-window (election-id uint) (window-start uint))
  (map-get? voting-velocity-windows { election-id: election-id, window-start: window-start })
)

(define-read-only (get-hourly-stats (election-id uint) (hour-block uint))
  (map-get? hourly-voting-stats { election-id: election-id, hour-block: hour-block })
)

(define-read-only (get-candidate-analytics (election-id uint) (candidate-id uint))
  (map-get? candidate-analytics { election-id: election-id, candidate-id: candidate-id })
)

(define-read-only (get-participation-rate (election-id uint))
  (let
    (
      (analytics (unwrap! (map-get? election-analytics { election-id: election-id }) (err "Analytics not found")))
      (election-data (unwrap! (map-get? elections { election-id: election-id }) (err "Election not found")))
      (total-registered (get total-registered-voters analytics))
      (total-votes (get total-votes election-data))
    )
    (if (> total-registered u0)
      (ok (/ (* total-votes u100) total-registered))
      (ok u0))
  )
)

(define-read-only (get-real-time-insights (election-id uint))
  (let
    (
      (analytics (unwrap! (map-get? election-analytics { election-id: election-id }) (err "Analytics not found")))
      (election-data (unwrap! (map-get? elections { election-id: election-id }) (err "Election not found")))
      (current-block stacks-block-height)
      (participation (unwrap-panic (get-participation-rate election-id)))
    )
    (ok {
      analytics-enabled: (get analytics-enabled analytics),
      current-participation-rate: participation,
      average-velocity: (get average-voting-velocity analytics),
      total-votes: (get total-votes election-data),
      election-progress: (if (and (>= current-block (get start-block election-data)) 
                                 (< current-block (get end-block election-data)))
                           (/ (* (- current-block (get start-block election-data)) u100) 
                              (- (get end-block election-data) (get start-block election-data)))
                           u0)
    })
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
