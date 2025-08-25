;; ChefChain: Culinary Cooking and Recipe Mastery Reward System
;; Version: 1.0.0

;; Constants
(define-constant KITCHEN_CAPACITY u2200000)
(define-constant BASE_COOKING_REWARD u28)
(define-constant CULINARY_BONUS u12)
(define-constant MAX_CHEF_LEVEL u16)
(define-constant ERR_INVALID_COOKING_ACTIVITY u1)
(define-constant ERR_NO_COOKING_TOKENS u2)
(define-constant ERR_KITCHEN_CAPACITY_EXCEEDED u3)
(define-constant BLOCKS_PER_CULINARY_SEASON u2016)
(define-constant INGREDIENT_PRESERVATION_MULTIPLIER u6)
(define-constant MIN_PRESERVATION_PERIOD u1008)
(define-constant EARLY_COOKING_PENALTY u18)

;; Data Variables
(define-data-var total-cooking-tokens-distributed uint u0)
(define-data-var total-cooking-activities uint u0)
(define-data-var kitchen-supervisor principal tx-sender)

;; Data Maps
(define-map chef-activities principal uint)
(define-map chef-cooking-tokens principal uint)
(define-map cooking-activity-start-time principal uint)
(define-map chef-culinary-level principal uint)
(define-map chef-last-activity principal uint)
(define-map chef-preserved-ingredients principal uint)
(define-map chef-preservation-start-block principal uint)
(define-map recipe-difficulty principal uint)
(define-map chef-signature-dishes principal uint)
(define-map cooking-technique-mastery principal uint)

;; Public Functions
(define-public (start-cooking-session (recipe-complexity uint) (cuisine-type uint))
  (let
    (
      (chef tx-sender)
    )
    (asserts! (and (> recipe-complexity u0) (> cuisine-type u0)) (err ERR_INVALID_COOKING_ACTIVITY))
    (map-set cooking-activity-start-time chef burn-block-height)
    (map-set recipe-difficulty chef recipe-complexity)
    (ok true)
  ))

(define-public (complete-dish-creation (recipe-complexity uint) (taste-rating uint))
  (let
    (
      (chef tx-sender)
      (start-block (default-to u0 (map-get? cooking-activity-start-time chef)))
      (blocks-cooking (- burn-block-height start-block))
      (last-activity-block (default-to u0 (map-get? chef-last-activity chef)))
      (culinary-level (default-to u0 (map-get? chef-culinary-level chef)))
      (capped-culinary (if (<= culinary-level MAX_CHEF_LEVEL) culinary-level MAX_CHEF_LEVEL))
      (technique-bonus (default-to u0 (map-get? cooking-technique-mastery chef)))
      (taste-bonus (/ (* taste-rating u8) u100))
      (cooking-reward (+ BASE_COOKING_REWARD (* capped-culinary CULINARY_BONUS) technique-bonus taste-bonus))
    )
    (asserts! (and (> start-block u0) (>= blocks-cooking recipe-complexity) (<= taste-rating u100)) (err ERR_INVALID_COOKING_ACTIVITY))
    
    (map-set chef-activities chef (+ (default-to u0 (map-get? chef-activities chef)) u1))
    (map-set chef-cooking-tokens chef (+ (default-to u0 (map-get? chef-cooking-tokens chef)) cooking-reward))
    
    (if (< (- burn-block-height last-activity-block) BLOCKS_PER_CULINARY_SEASON)
      (map-set chef-culinary-level chef (+ culinary-level u1))
      (map-set chef-culinary-level chef u1)
    )
    
    (if (>= taste-rating u85)
      (begin
        (map-set chef-signature-dishes chef (+ (default-to u0 (map-get? chef-signature-dishes chef)) u1))
        (map-set cooking-technique-mastery chef (+ technique-bonus u5))
      )
      true
    )
    
    (map-set chef-last-activity chef burn-block-height)
    (var-set total-cooking-activities (+ (var-get total-cooking-activities) u1))
    (var-set total-cooking-tokens-distributed (+ (var-get total-cooking-tokens-distributed) cooking-reward))
    
    (asserts! (<= (var-get total-cooking-tokens-distributed) KITCHEN_CAPACITY) (err ERR_KITCHEN_CAPACITY_EXCEEDED))
    (ok cooking-reward)
  ))

(define-public (claim-cooking-rewards)
  (let
    (
      (chef tx-sender)
      (token-balance (default-to u0 (map-get? chef-cooking-tokens chef)))
    )
    (asserts! (> token-balance u0) (err ERR_NO_COOKING_TOKENS))
    (map-set chef-cooking-tokens chef u0)
    (ok token-balance)
  ))

;; Ingredient Preservation Features
(define-public (preserve-ingredients (amount uint))
  (let
    (
      (chef tx-sender)
    )
    (asserts! (> amount u0) (err ERR_INVALID_COOKING_ACTIVITY))
    (asserts! (>= (var-get total-cooking-tokens-distributed) amount) (err ERR_KITCHEN_CAPACITY_EXCEEDED))
    
    (map-set chef-preserved-ingredients chef amount)
    (map-set chef-preservation-start-block chef burn-block-height)
    (var-set total-cooking-tokens-distributed (- (var-get total-cooking-tokens-distributed) amount))
    (ok amount)
  ))

(define-public (release-preserved-ingredients)
  (let
    (
      (chef tx-sender)
      (preserved-amount (default-to u0 (map-get? chef-preserved-ingredients chef)))
      (preservation-start-block (default-to u0 (map-get? chef-preservation-start-block chef)))
      (blocks-preserved (- burn-block-height preservation-start-block))
      (penalty (if (< blocks-preserved MIN_PRESERVATION_PERIOD) (/ (* preserved-amount EARLY_COOKING_PENALTY) u100) u0))
      (preservation-bonus (if (>= blocks-preserved MIN_PRESERVATION_PERIOD) (/ (* preserved-amount INGREDIENT_PRESERVATION_MULTIPLIER) u100) u0))
      (final-amount (+ (- preserved-amount penalty) preservation-bonus))
    )
    (asserts! (> preserved-amount u0) (err ERR_NO_COOKING_TOKENS))
    
    (map-set chef-preserved-ingredients chef u0)
    (map-set chef-preservation-start-block chef u0)
    (var-set total-cooking-tokens-distributed (+ (var-get total-cooking-tokens-distributed) final-amount))
    (ok final-amount)
  ))

(define-public (create-signature-dish (dish-name (string-utf8 64)) (innovation-score uint))
  (let
    (
      (chef tx-sender)
      (culinary-level (default-to u0 (map-get? chef-culinary-level chef)))
      (signature-count (default-to u0 (map-get? chef-signature-dishes chef)))
      (innovation-bonus (+ BASE_COOKING_REWARD (* innovation-score u3) (* signature-count u10)))
    )
    (asserts! (and (> (len dish-name) u0) (>= culinary-level u8) (> innovation-score u0)) (err ERR_INVALID_COOKING_ACTIVITY))
    
    (map-set chef-cooking-tokens chef (+ (default-to u0 (map-get? chef-cooking-tokens chef)) innovation-bonus))
    (var-set total-cooking-tokens-distributed (+ (var-get total-cooking-tokens-distributed) innovation-bonus))
    
    (ok innovation-bonus)
  ))

(define-public (host-cooking-class (student-count uint) (class-duration uint))
  (let
    (
      (chef tx-sender)
      (culinary-level (default-to u0 (map-get? chef-culinary-level chef)))
      (technique-mastery (default-to u0 (map-get? cooking-technique-mastery chef)))
      (teaching-bonus (+ (* student-count u20) (* class-duration u5) (* technique-mastery u2)))
    )
    (asserts! (and (> student-count u0) (> class-duration u0) (>= culinary-level u10)) (err ERR_INVALID_COOKING_ACTIVITY))
    
    (map-set chef-cooking-tokens chef (+ (default-to u0 (map-get? chef-cooking-tokens chef)) teaching-bonus))
    (var-set total-cooking-tokens-distributed (+ (var-get total-cooking-tokens-distributed) teaching-bonus))
    
    (ok teaching-bonus)
  ))

;; Read-Only Functions
(define-read-only (get-cooking-activity-count (user principal))
  (default-to u0 (map-get? chef-activities user)))

(define-read-only (get-cooking-token-balance (user principal))
  (default-to u0 (map-get? chef-cooking-tokens user)))

(define-read-only (get-culinary-level (user principal))
  (default-to u0 (map-get? chef-culinary-level user)))

(define-read-only (get-signature-dishes (user principal))
  (default-to u0 (map-get? chef-signature-dishes user)))

(define-read-only (get-preserved-ingredients (user principal))
  (default-to u0 (map-get? chef-preserved-ingredients user)))

(define-read-only (get-technique-mastery (user principal))
  (default-to u0 (map-get? cooking-technique-mastery user)))

(define-read-only (get-kitchen-stats)
  {
    total-cooking-activities: (var-get total-cooking-activities),
    total-cooking-tokens-distributed: (var-get total-cooking-tokens-distributed),
    kitchen-capacity: KITCHEN_CAPACITY
  })

(define-read-only (calculate-cooking-reward (culinary-level uint) (taste-rating uint) (technique-bonus uint))
  (let
    (
      (capped-culinary (if (<= culinary-level MAX_CHEF_LEVEL) culinary-level MAX_CHEF_LEVEL))
      (taste-bonus (/ (* taste-rating u8) u100))
    )
    (+ BASE_COOKING_REWARD (* capped-culinary CULINARY_BONUS) technique-bonus taste-bonus)
  ))

;; Private Functions
(define-private (is-kitchen-supervisor)
  (is-eq tx-sender (var-get kitchen-supervisor)))

(define-private (validate-cooking-parameters (recipe-complexity uint) (taste-rating uint))
  (and (> recipe-complexity u0) (<= taste-rating u100)))