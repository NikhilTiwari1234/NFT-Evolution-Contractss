;; NFT Evolution Contract
;; A smart contract that creates NFTs which evolve based on time and user interactions
;; The NFTs gain experience points and evolve through different stages

;; Define the NFT
(define-non-fungible-token evolving-nft uint)

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-token-not-found (err u102))
(define-constant err-invalid-evolution (err u103))
(define-constant err-invalid-input (err u104))

;; NFT metadata structure
(define-map nft-metadata uint {
  name: (string-ascii 50),
  stage: uint,
  experience: uint,
  last-interaction: uint,
  creation-time: uint
})

;; Evolution stages and requirements
(define-map evolution-requirements uint {
  min-experience: uint,
  min-time-elapsed: uint,
  stage-name: (string-ascii 20)
})

;; Token supply tracking
(define-data-var last-token-id uint u0)

;; Initialize evolution stages
(map-set evolution-requirements u1 {min-experience: u0, min-time-elapsed: u0, stage-name: "Egg"})
(map-set evolution-requirements u2 {min-experience: u100, min-time-elapsed: u86400, stage-name: "Hatchling"}) ;; 1 day
(map-set evolution-requirements u3 {min-experience: u500, min-time-elapsed: u604800, stage-name: "Adult"}) ;; 1 week
(map-set evolution-requirements u4 {min-experience: u1000, min-time-elapsed: u2592000, stage-name: "Elder"}) ;; 30 days

;; Function 1: Mint and Initialize NFT
;; Creates a new evolving NFT with initial stage and metadata
(define-public (mint-evolving-nft (name (string-ascii 50)) (recipient principal))
  (let ((token-id (+ (var-get last-token-id) u1)))
    (begin
      ;; Input validation
      (asserts! (> (len name) u0) err-invalid-input)
      (asserts! (is-standard recipient) err-invalid-input)
      
      ;; Mint the NFT
      (try! (nft-mint? evolving-nft token-id recipient))
      
      ;; Set initial metadata
      (map-set nft-metadata token-id {
        name: name,
        stage: u1, ;; Start at stage 1 (Egg)
        experience: u0,
        last-interaction: stacks-block-height,
        creation-time: stacks-block-height
      })
      
      ;; Update token counter
      (var-set last-token-id token-id)
      
      (ok token-id))))

;; Function 2: Interact and Evolve NFT
;; Allows users to interact with their NFT, gain experience, and potentially evolve
(define-public (interact-and-evolve (token-id uint) (action-type uint))
  (let (
    (current-owner (unwrap! (nft-get-owner? evolving-nft token-id) err-token-not-found))
    (current-metadata (unwrap! (map-get? nft-metadata token-id) err-token-not-found))
    (experience-gain (if (is-eq action-type u1) u10 
                     (if (is-eq action-type u2) u25 
                     (if (is-eq action-type u3) u50 u5)))) ;; Different actions give different XP
    (new-experience (+ (get experience current-metadata) experience-gain))
    (time-elapsed (- stacks-block-height (get creation-time current-metadata)))
    (current-stage (get stage current-metadata))
  )
    (begin
      ;; Check if caller owns the NFT
      (asserts! (is-eq tx-sender current-owner) err-not-token-owner)
      
      ;; Calculate potential new stage based on experience and time
      (let ((potential-stage (if (and (>= new-experience u1000) (>= time-elapsed u2592000)) u4
                             (if (and (>= new-experience u500) (>= time-elapsed u604800)) u3
                             (if (and (>= new-experience u100) (>= time-elapsed u86400)) u2
                             u1))))
            (final-stage (if (> potential-stage current-stage) potential-stage current-stage)))
        
        ;; Update NFT metadata
        (map-set nft-metadata token-id {
          name: (get name current-metadata),
          stage: final-stage,
          experience: new-experience,
          last-interaction: stacks-block-height,
          creation-time: (get creation-time current-metadata)
        })
        
        ;; Return success with evolution info
        (ok {
          evolved: (> final-stage current-stage),
          new-stage: final-stage,
          experience: new-experience
        })))))

;; Read-only functions for SIP-009 compliance
(define-read-only (get-last-token-id)
  (ok (var-get last-token-id)))

(define-read-only (get-token-uri (token-id uint))
  (ok none))

(define-read-only (get-owner (token-id uint))
  (ok (nft-get-owner? evolving-nft token-id)))

;; Get NFT metadata and evolution status
(define-read-only (get-nft-info (token-id uint))
  (match (map-get? nft-metadata token-id)
    nft-data (match (map-get? evolution-requirements (get stage nft-data))
               stage-info (ok {
                 metadata: nft-data,
                 stage-name: (get stage-name stage-info),
                 time-since-creation: (- stacks-block-height (get creation-time nft-data))
               })
               (err u404))
    (err u404)))

;; Check evolution eligibility
(define-read-only (check-evolution-eligibility (token-id uint))
  (match (map-get? nft-metadata token-id)
    metadata
      (let (
        (time-elapsed (- stacks-block-height (get creation-time metadata)))
        (current-experience (get experience metadata))
      )
        (ok {
          can-evolve-to-stage-2: (and (>= current-experience u100) (>= time-elapsed u86400)),
          can-evolve-to-stage-3: (and (>= current-experience u500) (>= time-elapsed u604800)),
          can-evolve-to-stage-4: (and (>= current-experience u1000) (>= time-elapsed u2592000))
        }))
    err-token-not-found))