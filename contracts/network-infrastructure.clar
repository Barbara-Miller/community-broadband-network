;; Network Infrastructure Contract
;; Manages community-owned broadband infrastructure with mesh networking,
;; volunteer coordination, and ISP connectivity management

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-data (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-insufficient-balance (err u105))
(define-constant err-maintenance-required (err u106))

;; Data variables
(define-data-var network-name (string-ascii 50) "Community Broadband Network")
(define-data-var total-nodes uint u0)
(define-data-var maintenance-fund uint u0)
(define-data-var emergency-contact principal contract-owner)
(define-data-var task-counter uint u0)
(define-data-var metric-counter uint u0)

;; Network node structure
(define-map network-nodes
  { node-id: uint }
  {
    owner: principal,
    location: (string-ascii 100),
    status: (string-ascii 20),
    ip-address: (string-ascii 45),
    bandwidth: uint,
    uptime: uint,
    last-maintenance: uint,
    connected-peers: (list 10 uint)
  }
)

;; Volunteer coordinator structure
(define-map volunteers
  { volunteer-id: principal }
  {
    name: (string-ascii 50),
    skills: (string-ascii 100),
    availability: bool,
    assigned-nodes: (list 5 uint),
    reputation-score: uint,
    total-tasks-completed: uint
  }
)

;; ISP backbone connection tracking
(define-map isp-connections
  { isp-id: uint }
  {
    provider-name: (string-ascii 50),
    connection-type: (string-ascii 30),
    bandwidth-capacity: uint,
    monthly-cost: uint,
    contract-expires: uint,
    reliability-score: uint
  }
)

;; Maintenance task management
(define-map maintenance-tasks
  { task-id: uint }
  {
    node-id: uint,
    task-type: (string-ascii 50),
    priority: uint,
    assigned-volunteer: (optional principal),
    created-at: uint,
    completed-at: (optional uint),
    estimated-cost: uint
  }
)

;; Network performance metrics
(define-map performance-metrics
  { metric-id: uint }
  {
    node-id: uint,
    timestamp: uint,
    bandwidth-usage: uint,
    latency: uint,
    packet-loss: uint,
    connection-stability: uint
  }
)

;; Node registration and management
(define-public (register-network-node
  (location (string-ascii 100))
  (ip-address (string-ascii 45))
  (bandwidth uint)
)
  (let
    (
      (node-id (+ (var-get total-nodes) u1))
      (new-node {
        owner: tx-sender,
        location: location,
        status: "active",
        ip-address: ip-address,
        bandwidth: bandwidth,
        uptime: u0,
        last-maintenance: stacks-block-height,
        connected-peers: (list)
      })
    )
    (asserts! (> bandwidth u0) err-invalid-data)
    (map-set network-nodes { node-id: node-id } new-node)
    (var-set total-nodes node-id)
    (ok node-id)
  )
)

;; Update node status and metrics
(define-public (update-node-status
  (node-id uint)
  (status (string-ascii 20))
  (uptime uint)
)
  (let
    (
      (existing-node (unwrap! (map-get? network-nodes { node-id: node-id }) err-not-found))
    )
    (asserts! (is-eq (get owner existing-node) tx-sender) err-unauthorized)
    (map-set network-nodes
      { node-id: node-id }
      (merge existing-node { status: status, uptime: uptime })
    )
    (ok true)
  )
)

;; Connect nodes in mesh topology
(define-public (connect-nodes
  (node-id uint)
  (peer-node-id uint)
)
  (let
    (
      (node (unwrap! (map-get? network-nodes { node-id: node-id }) err-not-found))
      (peer-exists (is-some (map-get? network-nodes { node-id: peer-node-id })))
      (current-peers (get connected-peers node))
    )
    (asserts! (is-eq (get owner node) tx-sender) err-unauthorized)
    (asserts! peer-exists err-not-found)
    (asserts! (not (is-eq node-id peer-node-id)) err-invalid-data)
    (asserts! (< (len current-peers) u10) err-invalid-data)
    
    (map-set network-nodes
      { node-id: node-id }
      (merge node { connected-peers: (unwrap-panic (as-max-len? (append current-peers peer-node-id) u10)) })
    )
    (ok true)
  )
)

;; Volunteer registration and management
(define-public (register-volunteer
  (name (string-ascii 50))
  (skills (string-ascii 100))
)
  (let
    (
      (volunteer-data {
        name: name,
        skills: skills,
        availability: true,
        assigned-nodes: (list),
        reputation-score: u100,
        total-tasks-completed: u0
      })
    )
    (map-set volunteers { volunteer-id: tx-sender } volunteer-data)
    (ok true)
  )
)

;; Assign maintenance task to volunteer
(define-public (create-maintenance-task
  (node-id uint)
  (task-type (string-ascii 50))
  (priority uint)
  (estimated-cost uint)
)
  (let
    (
      (task-id (+ (var-get task-counter) u1))
      (task-data {
        node-id: node-id,
        task-type: task-type,
        priority: priority,
        assigned-volunteer: none,
        created-at: stacks-block-height,
        completed-at: none,
        estimated-cost: estimated-cost
      })
    )
    (asserts! (is-some (map-get? network-nodes { node-id: node-id })) err-not-found)
    (asserts! (<= priority u5) err-invalid-data)
    (map-set maintenance-tasks { task-id: task-id } task-data)
    (var-set task-counter task-id)
    (ok task-id)
  )
)

;; Assign task to volunteer
(define-public (assign-maintenance-task
  (task-id uint)
  (volunteer-id principal)
)
  (let
    (
      (task (unwrap! (map-get? maintenance-tasks { task-id: task-id }) err-not-found))
      (volunteer (unwrap! (map-get? volunteers { volunteer-id: volunteer-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (get availability volunteer) err-unauthorized)
    (asserts! (is-none (get assigned-volunteer task)) err-already-exists)
    
    (map-set maintenance-tasks
      { task-id: task-id }
      (merge task { assigned-volunteer: (some volunteer-id) })
    )
    (ok true)
  )
)

;; Complete maintenance task
(define-public (complete-maintenance-task
  (task-id uint)
)
  (let
    (
      (task (unwrap! (map-get? maintenance-tasks { task-id: task-id }) err-not-found))
      (volunteer-id (unwrap! (get assigned-volunteer task) err-unauthorized))
      (volunteer (unwrap! (map-get? volunteers { volunteer-id: volunteer-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender volunteer-id) err-unauthorized)
    (asserts! (is-none (get completed-at task)) err-already-exists)
    
    ;; Mark task as completed
    (map-set maintenance-tasks
      { task-id: task-id }
      (merge task { completed-at: (some stacks-block-height) })
    )
    
    ;; Update volunteer reputation and completed tasks
    (map-set volunteers
      { volunteer-id: volunteer-id }
      (merge volunteer {
        reputation-score: (+ (get reputation-score volunteer) u10),
        total-tasks-completed: (+ (get total-tasks-completed volunteer) u1)
      })
    )
    
    ;; Update node maintenance timestamp
    (let
      (
        (node (unwrap-panic (map-get? network-nodes { node-id: (get node-id task) })))
      )
      (map-set network-nodes
        { node-id: (get node-id task) }
        (merge node { last-maintenance: stacks-block-height })
      )
    )
    (ok true)
  )
)

;; ISP connection management
(define-public (register-isp-connection
  (provider-name (string-ascii 50))
  (connection-type (string-ascii 30))
  (bandwidth-capacity uint)
  (monthly-cost uint)
  (contract-duration uint)
)
  (let
    (
      (isp-id u1) ;; Simplified for demo
      (connection-data {
        provider-name: provider-name,
        connection-type: connection-type,
        bandwidth-capacity: bandwidth-capacity,
        monthly-cost: monthly-cost,
        contract-expires: (+ stacks-block-height contract-duration),
        reliability-score: u100
      })
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> bandwidth-capacity u0) err-invalid-data)
    (map-set isp-connections { isp-id: isp-id } connection-data)
    (ok isp-id)
  )
)

;; Record performance metrics
(define-public (record-performance-metrics
  (node-id uint)
  (bandwidth-usage uint)
  (latency uint)
  (packet-loss uint)
  (connection-stability uint)
)
  (let
    (
      (metric-id (+ (var-get metric-counter) u1))
      (metrics-data {
        node-id: node-id,
        timestamp: stacks-block-height,
        bandwidth-usage: bandwidth-usage,
        latency: latency,
        packet-loss: packet-loss,
        connection-stability: connection-stability
      })
    )
    (asserts! (is-some (map-get? network-nodes { node-id: node-id })) err-not-found)
    (asserts! (<= packet-loss u100) err-invalid-data)
    (asserts! (<= connection-stability u100) err-invalid-data)
    (map-set performance-metrics { metric-id: metric-id } metrics-data)
    (var-set metric-counter metric-id)
    (ok metric-id)
  )
)

;; Funding and financial management
(define-public (contribute-to-maintenance-fund
  (amount uint)
)
  (begin
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set maintenance-fund (+ (var-get maintenance-fund) amount))
    (ok true)
  )
)

;; Emergency network shutdown
(define-public (emergency-network-shutdown)
  (begin
    (asserts! (is-eq tx-sender (var-get emergency-contact)) err-unauthorized)
    ;; Logic to gracefully shutdown network nodes would go here
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-network-info)
  {
    name: (var-get network-name),
    total-nodes: (var-get total-nodes),
    maintenance-fund: (var-get maintenance-fund),
    emergency-contact: (var-get emergency-contact)
  }
)

(define-read-only (get-node-info (node-id uint))
  (map-get? network-nodes { node-id: node-id })
)

(define-read-only (get-volunteer-info (volunteer-id principal))
  (map-get? volunteers { volunteer-id: volunteer-id })
)

(define-read-only (get-maintenance-task (task-id uint))
  (map-get? maintenance-tasks { task-id: task-id })
)

(define-read-only (get-isp-connection (isp-id uint))
  (map-get? isp-connections { isp-id: isp-id })
)

(define-read-only (get-performance-metrics (metric-id uint))
  (map-get? performance-metrics { metric-id: metric-id })
)
