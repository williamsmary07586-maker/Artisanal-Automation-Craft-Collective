;; algorithmic-sourdough-starter-incubator
;; Ferments code using small-batch, organic programming methodologies.
;; Just as sourdough requires patience, care, and the right environment to develop its complex flavors,
;; this contract nurtures algorithmic cultures that grow stronger and more sophisticated over time.

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u200))
(define-constant ERR_STARTER_NOT_FOUND (err u201))
(define-constant ERR_BATCH_NOT_FOUND (err u202))
(define-constant ERR_INSUFFICIENT_CULTURE (err u203))
(define-constant ERR_FERMENTATION_FAILED (err u204))
(define-constant ERR_INVALID_TEMPERATURE (err u205))
(define-constant ERR_CONTAMINATION_RISK (err u206))
(define-constant ERR_BATCH_FULL (err u207))
(define-constant ERR_ALREADY_CULTIVATING (err u208))
(define-constant ERR_NOT_MATURE_ENOUGH (err u209))

(define-constant MIN_TEMPERATURE u18) ;; 18C
(define-constant MAX_TEMPERATURE u30) ;; 30C
(define-constant OPTIMAL_TEMPERATURE u24) ;; 24C
(define-constant MIN_FERMENTATION_TIME u24) ;; 24 blocks minimum
(define-constant MAX_BATCH_SIZE u50)
(define-constant BASE_CULTIVATION_FEE u500000) ;; 0.5 STX in micro-STX
(define-constant MATURATION_THRESHOLD u80)
(define-constant SHARING_REWARD u100000) ;; 0.1 STX reward for sharing

;; Data Variables
(define-data-var next-starter-id uint u1)
(define-data-var next-batch-id uint u1)
(define-data-var next-culture-id uint u1)
(define-data-var total-starters-created uint u0)
(define-data-var total-batches-fermented uint u0)
(define-data-var global-temperature uint OPTIMAL_TEMPERATURE)
(define-data-var incubator-active bool true)

;; Data Maps

;; Sourdough starter registry with algorithmic properties
(define-map sourdough-starters
    uint ;; starter-id
    {
        creator: principal,
        name: (string-ascii 40),
        origin-story: (string-ascii 150),
        age: uint, ;; in blocks
        strength: uint, ;; 1-100
        flavor-profile: (string-ascii 30),
        acidity-level: uint, ;; 1-100
        yeast-activity: uint, ;; 1-100
        bacterial-culture: (string-ascii 25),
        feeding-schedule: uint, ;; blocks between feedings
        organic-certification: bool,
        sharing-enabled: bool,
        created-at: uint,
        last-fed: uint
    }
)

;; Algorithm cultivation batches
(define-map cultivation-batches
    uint ;; batch-id
    {
        cultivator: principal,
        starter-id: uint,
        algorithm-type: (string-ascii 30),
        complexity-level: uint, ;; 1-100
        fermentation-start: uint,
        fermentation-duration: uint,
        temperature-range: { min: uint, max: uint },
        ingredients: (list 10 (string-ascii 20)),
        organic-methods-used: bool,
        current-ph: uint, ;; pH * 10 (e.g., 45 = 4.5 pH)
        culture-density: uint,
        maturation-level: uint, ;; 0-100
        batch-status: uint, ;; 0=started, 1=fermenting, 2=mature, 3=ready, 4=harvested
        quality-metrics: { 
            consistency: uint,
            complexity: uint,
            sustainability: uint,
            innovation: uint
        }
    }
)

;; Algorithmic cultures and their properties
(define-map algorithmic-cultures
    uint ;; culture-id
    {
        discoverer: principal,
        culture-name: (string-ascii 35),
        biological-origin: (string-ascii 40),
        programming-characteristics: (string-ascii 100),
        optimal-conditions: {
            temperature: uint,
            humidity: uint,
            acidity: uint,
            feeding-frequency: uint
        },
        symbiotic-relationships: (list 5 (string-ascii 25)),
        computational-benefits: (string-ascii 80),
        stability-rating: uint, ;; 1-100
        adaptation-speed: uint, ;; 1-100
        discovered-at: uint,
        samples-shared: uint
    }
)

;; Community sharing network
(define-map starter-sharing
    { sharer: principal, recipient: principal, starter-id: uint }
    {
        shared-at: uint,
        cultivation-notes: (string-ascii 100),
        adaptation-tips: (string-ascii 100),
        sharing-terms: (string-ascii 50),
        success-rate: uint,
        feedback-given: bool
    }
)

;; Fermentation environment tracking
(define-map incubator-conditions
    uint ;; timestamp (stacks-block-height)
    {
        temperature: uint,
        humidity: uint,
        air-quality: uint,
        contamination-risk: uint,
        optimal-zones: (list 5 uint), ;; batch-ids in optimal conditions
        monitoring-active: bool
    }
)

;; Cultivator profiles and expertise
(define-map cultivator-profiles
    principal ;; cultivator
    {
        experience-level: uint,
        specializations: (list 3 (string-ascii 25)),
        successful-batches: uint,
        failed-batches: uint,
        innovation-score: uint,
        community-rating: uint,
        organic-commitment: bool,
        mentorship-available: bool,
        total-contributions: uint,
        certification-level: (string-ascii 20)
    }
)

;; Recipe and methodology tracking
(define-map fermentation-recipes
    { creator: principal, recipe-id: uint }
    {
        recipe-name: (string-ascii 40),
        methodology: (string-ascii 200),
        ingredient-ratios: (list 8 { ingredient: (string-ascii 20), ratio: uint }),
        time-complexity: uint,
        success-rate: uint,
        organic-score: uint,
        community-tested: bool,
        open-source: bool,
        created-at: uint,
        usage-count: uint
    }
)

;; Private Functions

;; Calculate fermentation health score based on multiple factors
(define-private (calculate-fermentation-health 
    (ph uint) 
    (temperature uint) 
    (culture-density uint) 
    (age uint)
    )
    (let 
        (
            (ph-score (if (and (>= ph u35) (<= ph u45)) u25 u0)) ;; optimal pH 3.5-4.5
            (temp-score (if (and (>= temperature MIN_TEMPERATURE) (<= temperature MAX_TEMPERATURE)) u25 u0))
            (density-score (if (>= culture-density u50) u25 u0))
            (age-score (if (>= age u48) u25 u0)) ;; at least 48 blocks old
            (total-score (+ ph-score temp-score density-score age-score))
        )
        total-score
    )
)

;; Determine optimal feeding schedule based on culture characteristics
(define-private (calculate-feeding-schedule 
    (yeast-activity uint) 
    (bacterial-culture-strength uint) 
    (temperature uint)
    )
    (let 
        (
            (base-schedule u12) ;; 12 blocks base
            (activity-modifier (/ yeast-activity u10))
            (culture-modifier (/ bacterial-culture-strength u20))
            (temp-modifier (if (> temperature OPTIMAL_TEMPERATURE) u2 u0))
            (calculated-schedule (+ base-schedule activity-modifier culture-modifier temp-modifier))
        )
        (if (>= calculated-schedule u6) (if (<= calculated-schedule u24) calculated-schedule u24) u6) ;; between 6-24 blocks
    )
)

;; Calculate maturation progress
(define-private (calculate-maturation-progress 
    (fermentation-time uint) 
    (temperature uint) 
    (culture-density uint)
    )
    (let 
        (
            (time-factor (if (<= (/ (* fermentation-time u100) u72) u50) (/ (* fermentation-time u100) u72) u50)) ;; max 50% from time (72 blocks = full time factor)
            (temp-factor (if (is-eq temperature OPTIMAL_TEMPERATURE) u30 u15)) ;; optimal temp gives 30%, others 15%
            (density-factor (/ culture-density u5)) ;; max 20% from density
            (total-progress (+ time-factor temp-factor density-factor))
        )
(if (<= total-progress u100) total-progress u100)
    )
)

;; Public Functions

;; Initialize the incubator environment
(define-public (initialize-incubator-environment)
    (begin
        ;; Set up initial culture types
        (map-set algorithmic-cultures u1
            {
                discoverer: CONTRACT_OWNER,
                culture-name: "Lactobacillus-Algorithm-Synth",
                biological-origin: "Traditional European sourdough cultures",
                programming-characteristics: "Efficient sorting algorithms with natural fermentation patterns",
                optimal-conditions: { temperature: u24, humidity: u65, acidity: u40, feeding-frequency: u12 },
                symbiotic-relationships: (list "Saccharomyces" "Wild-Yeast" "Acetobacter"),
                computational-benefits: "Self-optimizing recursive functions with organic error correction",
                stability-rating: u85,
                adaptation-speed: u70,
                discovered-at: stacks-block-height,
                samples-shared: u0
            }
        )
        
        ;; Initialize environment conditions
        (map-set incubator-conditions stacks-block-height
            {
                temperature: OPTIMAL_TEMPERATURE,
                humidity: u65,
                air-quality: u90,
                contamination-risk: u5,
                optimal-zones: (list),
                monitoring-active: true
            }
        )
        
        (var-set next-culture-id u2)
        (ok true)
    )
)

;; Create a new sourdough starter with algorithmic properties
(define-public (create-sourdough-starter 
    (name (string-ascii 40))
    (origin-story (string-ascii 150))
    (flavor-profile (string-ascii 30))
    (bacterial-culture (string-ascii 25))
    (organic-certification bool)
    )
    (let 
        (
            (starter-id (var-get next-starter-id))
            (initial-strength u20)
            (feeding-schedule (calculate-feeding-schedule u30 u40 (var-get global-temperature)))
        )
        (asserts! (var-get incubator-active) ERR_NOT_AUTHORIZED)
        
        (map-set sourdough-starters starter-id
            {
                creator: tx-sender,
                name: name,
                origin-story: origin-story,
                age: u0,
                strength: initial-strength,
                flavor-profile: flavor-profile,
                acidity-level: u40, ;; neutral starting point
                yeast-activity: u30,
                bacterial-culture: bacterial-culture,
                feeding-schedule: feeding-schedule,
                organic-certification: organic-certification,
                sharing-enabled: true,
                created-at: stacks-block-height,
                last-fed: stacks-block-height
            }
        )
        
        ;; Initialize or update cultivator profile
        (let 
            (
                (current-profile (default-to 
                    { experience-level: u1, specializations: (list), successful-batches: u0, 
                      failed-batches: u0, innovation-score: u10, community-rating: u50, 
                      organic-commitment: organic-certification, mentorship-available: false, 
                      total-contributions: u0, certification-level: "beginner" }
                    (map-get? cultivator-profiles tx-sender)
                ))
            )
            (map-set cultivator-profiles tx-sender 
                (merge current-profile { total-contributions: (+ (get total-contributions current-profile) u1) })
            )
        )
        
        (var-set next-starter-id (+ starter-id u1))
        (var-set total-starters-created (+ (var-get total-starters-created) u1))
        
        (ok starter-id)
    )
)

;; Start a cultivation batch
(define-public (start-cultivation-batch 
    (starter-id uint)
    (algorithm-type (string-ascii 30))
    (complexity-level uint)
    (ingredients (list 10 (string-ascii 20)))
    (organic-methods-used bool)
    )
    (let 
        (
            (batch-id (var-get next-batch-id))
            (starter-data (unwrap! (map-get? sourdough-starters starter-id) ERR_STARTER_NOT_FOUND))
            (current-temp (var-get global-temperature))
        )
        (asserts! (is-eq (get creator starter-data) tx-sender) ERR_NOT_AUTHORIZED)
        (asserts! (<= complexity-level u100) ERR_INSUFFICIENT_CULTURE)
        (asserts! (>= (get strength starter-data) u30) ERR_INSUFFICIENT_CULTURE)
        (asserts! (and (>= current-temp MIN_TEMPERATURE) (<= current-temp MAX_TEMPERATURE)) ERR_INVALID_TEMPERATURE)
        
        (map-set cultivation-batches batch-id
            {
                cultivator: tx-sender,
                starter-id: starter-id,
                algorithm-type: algorithm-type,
                complexity-level: complexity-level,
                fermentation-start: stacks-block-height,
                fermentation-duration: u0,
                temperature-range: { min: current-temp, max: current-temp },
                ingredients: ingredients,
                organic-methods-used: organic-methods-used,
                current-ph: u40, ;; starting pH
                culture-density: u30,
                maturation-level: u0,
                batch-status: u0, ;; started
                quality-metrics: { consistency: u0, complexity: u0, sustainability: u0, innovation: u0 }
            }
        )
        
        ;; Transfer cultivation fee
        (try! (stx-transfer? BASE_CULTIVATION_FEE tx-sender CONTRACT_OWNER))
        
        (var-set next-batch-id (+ batch-id u1))
        (ok batch-id)
    )
)

;; Monitor and update fermentation progress
(define-public (update-fermentation-progress 
    (batch-id uint)
    (current-ph uint)
    (culture-density uint)
    )
    (let 
        (
            (batch-data (unwrap! (map-get? cultivation-batches batch-id) ERR_BATCH_NOT_FOUND))
            (fermentation-time (- stacks-block-height (get fermentation-start batch-data)))
            (current-temp (var-get global-temperature))
            (maturation (calculate-maturation-progress fermentation-time current-temp culture-density))
            (health-score (calculate-fermentation-health current-ph current-temp culture-density fermentation-time))
        )
        (asserts! (is-eq (get cultivator batch-data) tx-sender) ERR_NOT_AUTHORIZED)
        (asserts! (< (get batch-status batch-data) u2) ERR_BATCH_NOT_FOUND)
        (asserts! (and (>= current-ph u20) (<= current-ph u60)) ERR_CONTAMINATION_RISK)
        
        ;; Update batch status based on maturation
        (let 
            (
                (new-status 
                    (if (>= maturation MATURATION_THRESHOLD)
                        u2 ;; mature
                        (if (>= fermentation-time MIN_FERMENTATION_TIME)
                            u1 ;; fermenting
                            u0 ;; started
                        )
                    )
                )
            )
            (map-set cultivation-batches batch-id (merge batch-data 
                {
                    fermentation-duration: fermentation-time,
                    current-ph: current-ph,
                    culture-density: culture-density,
                    maturation-level: maturation,
                    batch-status: new-status,
                    quality-metrics: (merge (get quality-metrics batch-data) 
                        { consistency: health-score, complexity: (get complexity-level batch-data) }
                    )
                }
            ))
        )
        
        (ok maturation)
    )
)

;; Harvest a mature batch
(define-public (harvest-batch 
    (batch-id uint)
    (quality-assessment uint)
    (innovation-score uint)
    )
    (let 
        (
            (batch-data (unwrap! (map-get? cultivation-batches batch-id) ERR_BATCH_NOT_FOUND))
            (starter-data (unwrap! (map-get? sourdough-starters (get starter-id batch-data)) ERR_STARTER_NOT_FOUND))
        )
        (asserts! (is-eq (get cultivator batch-data) tx-sender) ERR_NOT_AUTHORIZED)
        (asserts! (>= (get maturation-level batch-data) MATURATION_THRESHOLD) ERR_NOT_MATURE_ENOUGH)
        (asserts! (is-eq (get batch-status batch-data) u2) ERR_NOT_MATURE_ENOUGH)
        (asserts! (<= quality-assessment u100) ERR_INSUFFICIENT_CULTURE)
        
        ;; Update batch to harvested status
        (map-set cultivation-batches batch-id (merge batch-data 
            {
                batch-status: u4, ;; harvested
                quality-metrics: (merge (get quality-metrics batch-data) 
                    {
                        consistency: quality-assessment,
                        innovation: innovation-score,
                        sustainability: (if (get organic-methods-used batch-data) u90 u60)
                    }
                )
            }
        ))
        
        ;; Update starter strength based on successful batch
        (map-set sourdough-starters (get starter-id batch-data) (merge starter-data 
            {
                strength: (if (<= (+ (get strength starter-data) u5) u100) (+ (get strength starter-data) u5) u100),
                age: (+ (get age starter-data) (get fermentation-duration batch-data))
            }
        ))
        
        ;; Update cultivator profile
        (let 
            (
                (profile (unwrap! (map-get? cultivator-profiles tx-sender) ERR_NOT_AUTHORIZED))
            )
            (map-set cultivator-profiles tx-sender (merge profile 
                {
                    successful-batches: (+ (get successful-batches profile) u1),
                    innovation-score: (if (<= (+ (get innovation-score profile) (/ innovation-score u10)) u100) (+ (get innovation-score profile) (/ innovation-score u10)) u100),
                    experience-level: (if (<= (+ (get experience-level profile) u1) u100) (+ (get experience-level profile) u1) u100)
                }
            ))
        )
        
        (var-set total-batches-fermented (+ (var-get total-batches-fermented) u1))
        (ok quality-assessment)
    )
)

;; Share starter with community
(define-public (share-starter 
    (starter-id uint)
    (recipient principal)
    (cultivation-notes (string-ascii 100))
    (adaptation-tips (string-ascii 100))
    )
    (let 
        (
            (starter-data (unwrap! (map-get? sourdough-starters starter-id) ERR_STARTER_NOT_FOUND))
        )
        (asserts! (is-eq (get creator starter-data) tx-sender) ERR_NOT_AUTHORIZED)
        (asserts! (get sharing-enabled starter-data) ERR_NOT_AUTHORIZED)
        (asserts! (>= (get strength starter-data) u50) ERR_INSUFFICIENT_CULTURE)
        
        ;; Record the sharing transaction
        (map-set starter-sharing { sharer: tx-sender, recipient: recipient, starter-id: starter-id }
            {
                shared-at: stacks-block-height,
                cultivation-notes: cultivation-notes,
                adaptation-tips: adaptation-tips,
                sharing-terms: "Open community sharing",
                success-rate: u0, ;; to be updated later
                feedback-given: false
            }
        )
        
        ;; Reward the sharer
        (try! (stx-transfer? SHARING_REWARD CONTRACT_OWNER tx-sender))
        
        (ok true)
    )
)

;; Feed starter to maintain health
(define-public (feed-starter 
    (starter-id uint)
    (nutrients (string-ascii 30))
    )
    (let 
        (
            (starter-data (unwrap! (map-get? sourdough-starters starter-id) ERR_STARTER_NOT_FOUND))
            (time-since-last-feeding (- stacks-block-height (get last-fed starter-data)))
        )
        (asserts! (is-eq (get creator starter-data) tx-sender) ERR_NOT_AUTHORIZED)
        (asserts! (>= time-since-last-feeding (get feeding-schedule starter-data)) ERR_ALREADY_CULTIVATING)
        
        ;; Update starter health
        (map-set sourdough-starters starter-id (merge starter-data 
            {
                strength: (if (<= (+ (get strength starter-data) u2) u100) (+ (get strength starter-data) u2) u100),
                yeast-activity: (if (<= (+ (get yeast-activity starter-data) u1) u100) (+ (get yeast-activity starter-data) u1) u100),
                age: (+ (get age starter-data) time-since-last-feeding),
                last-fed: stacks-block-height
            }
        ))
        
        (ok true)
    )
)

;; Read-only functions

;; Get starter details
(define-read-only (get-starter-details (starter-id uint))
    (map-get? sourdough-starters starter-id)
)

;; Get batch information
(define-read-only (get-batch-details (batch-id uint))
    (map-get? cultivation-batches batch-id)
)

;; Get cultivator profile
(define-read-only (get-cultivator-profile (cultivator principal))
    (map-get? cultivator-profiles cultivator)
)

;; Get culture information
(define-read-only (get-culture-info (culture-id uint))
    (map-get? algorithmic-cultures culture-id)
)

;; Get sharing details
(define-read-only (get-sharing-details (sharer principal) (recipient principal) (starter-id uint))
    (map-get? starter-sharing { sharer: sharer, recipient: recipient, starter-id: starter-id })
)

;; Get current incubator conditions
(define-read-only (get-incubator-conditions)
    (map-get? incubator-conditions stacks-block-height)
)

;; Get global statistics
(define-read-only (get-incubator-stats)
    {
        total-starters: (var-get total-starters-created),
        total-batches: (var-get total-batches-fermented),
        current-temperature: (var-get global-temperature),
        active: (var-get incubator-active),
        total-cultures: (- (var-get next-culture-id) u1)
    }
)

;; Check if starter needs feeding
(define-read-only (needs-feeding (starter-id uint))
    (match (map-get? sourdough-starters starter-id)
        starter-data 
        (ok {
            starter-id: starter-id,
            needs-feeding: (>= (- stacks-block-height (get last-fed starter-data)) (get feeding-schedule starter-data)),
            time-since-feeding: (- stacks-block-height (get last-fed starter-data)),
            next-feeding-due: (+ (get last-fed starter-data) (get feeding-schedule starter-data))
        })
        (err ERR_STARTER_NOT_FOUND)
    )
)

