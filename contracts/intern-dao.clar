;; InternDAO - Decentralized Internship Network
;; A platform for verified industry placements connecting students with companies

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-input (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-status (err u105))
(define-constant err-application-not-found (err u106))
(define-constant err-certificate-not-found (err u107))
(define-constant err-invalid-rating (err u108))

;; Data Variables
(define-data-var company-counter uint u0)
(define-data-var student-counter uint u0)
(define-data-var internship-counter uint u0)
(define-data-var application-counter uint u0)
(define-data-var certificate-counter uint u0)

;; Company Profile Structure
(define-map companies
  { company-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    industry: (string-ascii 50),
    description: (string-ascii 500),
    location: (string-ascii 100),
    website: (string-ascii 100),
    verified: bool,
    rating: uint,
    total-ratings: uint,
    created-at: uint
  }
)

;; Student Profile Structure
(define-map students
  { student-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    email: (string-ascii 100),
    university: (string-ascii 100),
    major: (string-ascii 50),
    skills: (string-ascii 300),
    experience: (string-ascii 500),
    gpa: uint,
    graduation-year: uint,
    rating: uint,
    total-ratings: uint,
    created-at: uint
  }
)

;; Internship Structure
(define-map internships
  { internship-id: uint }
  {
    company-id: uint,
    title: (string-ascii 100),
    description: (string-ascii 500),
    requirements: (string-ascii 400),
    location: (string-ascii 100),
    duration: uint,
    stipend: uint,
    remote: bool,
    status: (string-ascii 20),
    max-applications: uint,
    current-applications: uint,
    created-at: uint,
    deadline: uint
  }
)

;; Application Structure
(define-map applications
  { application-id: uint }
  {
    internship-id: uint,
    student-id: uint,
    cover-letter: (string-ascii 1000),
    status: (string-ascii 20),
    applied-at: uint,
    reviewed-at: (optional uint),
    start-date: (optional uint),
    end-date: (optional uint)
  }
)

;; Certificate Structure
(define-map certificates
  { certificate-id: uint }
  {
    application-id: uint,
    student-id: uint,
    company-id: uint,
    internship-title: (string-ascii 100),
    completion-date: uint,
    performance-rating: uint,
    skills-gained: (string-ascii 300),
    verified: bool,
    issued-at: uint
  }
)

;; Principal to Company/Student mapping
(define-map principal-to-company principal uint)
(define-map principal-to-student principal uint)

;; Company ratings tracking
(define-map company-ratings
  { company-id: uint, rater: principal }
  { rating: uint, comment: (string-ascii 200) }
)

;; Student ratings tracking
(define-map student-ratings
  { student-id: uint, rater: principal }
  { rating: uint, comment: (string-ascii 200) }
)

;; Private Functions
(define-private (get-next-company-id)
  (let ((current-id (var-get company-counter)))
    (var-set company-counter (+ current-id u1))
    (+ current-id u1)
  )
)

(define-private (get-next-student-id)
  (let ((current-id (var-get student-counter)))
    (var-set student-counter (+ current-id u1))
    (+ current-id u1)
  )
)

(define-private (get-next-internship-id)
  (let ((current-id (var-get internship-counter)))
    (var-set internship-counter (+ current-id u1))
    (+ current-id u1)
  )
)

(define-private (get-next-application-id)
  (let ((current-id (var-get application-counter)))
    (var-set application-counter (+ current-id u1))
    (+ current-id u1)
  )
)

(define-private (get-next-certificate-id)
  (let ((current-id (var-get certificate-counter)))
    (var-set certificate-counter (+ current-id u1))
    (+ current-id u1)
  )
)

(define-private (is-valid-rating (rating uint))
  (and (>= rating u1) (<= rating u5))
)

(define-private (calculate-average-rating (current-rating uint) (total-ratings uint) (new-rating uint))
  (if (is-eq total-ratings u0)
    new-rating
    (/ (+ (* current-rating total-ratings) new-rating) (+ total-ratings u1))
  )
)

;; Public Functions

;; Company Registration
(define-public (register-company 
  (name (string-ascii 100))
  (industry (string-ascii 50))
  (description (string-ascii 500))
  (location (string-ascii 100))
  (website (string-ascii 100))
)
  (let 
    (
      (company-id (get-next-company-id))
      (existing-company (map-get? principal-to-company tx-sender))
    )
    (asserts! (is-none existing-company) err-already-exists)
    (asserts! (> (len name) u0) err-invalid-input)
    (asserts! (> (len industry) u0) err-invalid-input)
    
    (map-set companies
      { company-id: company-id }
      {
        owner: tx-sender,
        name: name,
        industry: industry,
        description: description,
        location: location,
        website: website,
        verified: false,
        rating: u0,
        total-ratings: u0,
        created-at: stacks-block-height
      }
    )
    
    (map-set principal-to-company tx-sender company-id)
    (ok company-id)
  )
)

;; Student Registration
(define-public (register-student
  (name (string-ascii 100))
  (email (string-ascii 100))
  (university (string-ascii 100))
  (major (string-ascii 50))
  (skills (string-ascii 300))
  (experience (string-ascii 500))
  (gpa uint)
  (graduation-year uint)
)
  (let 
    (
      (student-id (get-next-student-id))
      (existing-student (map-get? principal-to-student tx-sender))
    )
    (asserts! (is-none existing-student) err-already-exists)
    (asserts! (> (len name) u0) err-invalid-input)
    (asserts! (> (len email) u0) err-invalid-input)
    (asserts! (<= gpa u400) err-invalid-input) ;; Max GPA of 4.00 (stored as 400)
    
    (map-set students
      { student-id: student-id }
      {
        owner: tx-sender,
        name: name,
        email: email,
        university: university,
        major: major,
        skills: skills,
        experience: experience,
        gpa: gpa,
        graduation-year: graduation-year,
        rating: u0,
        total-ratings: u0,
        created-at: stacks-block-height
      }
    )
    
    (map-set principal-to-student tx-sender student-id)
    (ok student-id)
  )
)

;; Create Internship
(define-public (create-internship
  (title (string-ascii 100))
  (description (string-ascii 500))
  (requirements (string-ascii 400))
  (location (string-ascii 100))
  (duration uint)
  (stipend uint)
  (remote bool)
  (max-applications uint)
  (deadline uint)
)
  (let 
    (
      (internship-id (get-next-internship-id))
      (company-id-result (map-get? principal-to-company tx-sender))
    )
    (asserts! (is-some company-id-result) err-unauthorized)
    (asserts! (> (len title) u0) err-invalid-input)
    (asserts! (> (len description) u0) err-invalid-input)
    (asserts! (> duration u0) err-invalid-input)
    (asserts! (> max-applications u0) err-invalid-input)
    (asserts! (> deadline stacks-block-height) err-invalid-input)
    
    (let ((company-id (unwrap-panic company-id-result)))
      (map-set internships
        { internship-id: internship-id }
        {
          company-id: company-id,
          title: title,
          description: description,
          requirements: requirements,
          location: location,
          duration: duration,
          stipend: stipend,
          remote: remote,
          status: "active",
          max-applications: max-applications,
          current-applications: u0,
          created-at: stacks-block-height,
          deadline: deadline
        }
      )
      (ok internship-id)
    )
  )
)

;; Apply for Internship
(define-public (apply-for-internship
  (internship-id uint)
  (cover-letter (string-ascii 1000))
)
  (let 
    (
      (application-id (get-next-application-id))
      (student-id-result (map-get? principal-to-student tx-sender))
      (internship-result (map-get? internships { internship-id: internship-id }))
    )
    (asserts! (is-some student-id-result) err-unauthorized)
    (asserts! (is-some internship-result) err-not-found)
    (asserts! (> (len cover-letter) u0) err-invalid-input)
    
    (let 
      (
        (student-id (unwrap-panic student-id-result))
        (internship (unwrap-panic internship-result))
      )
      (asserts! (is-eq (get status internship) "active") err-invalid-status)
      (asserts! (< (get current-applications internship) (get max-applications internship)) err-invalid-input)
      (asserts! (< stacks-block-height (get deadline internship)) err-invalid-input)
      
      (map-set applications
        { application-id: application-id }
        {
          internship-id: internship-id,
          student-id: student-id,
          cover-letter: cover-letter,
          status: "pending",
          applied-at: stacks-block-height,
          reviewed-at: none,
          start-date: none,
          end-date: none
        }
      )
      
      ;; Update internship application count
      (map-set internships
        { internship-id: internship-id }
        (merge internship { current-applications: (+ (get current-applications internship) u1) })
      )
      
      (ok application-id)
    )
  )
)

;; Review Application (Company only)
(define-public (review-application
  (application-id uint)
  (new-status (string-ascii 20))
  (start-date (optional uint))
  (end-date (optional uint))
)
  (let 
    (
      (application-result (map-get? applications { application-id: application-id }))
      (company-id-result (map-get? principal-to-company tx-sender))
    )
    (asserts! (is-some application-result) err-application-not-found)
    (asserts! (is-some company-id-result) err-unauthorized)
    
    (let 
      (
        (application (unwrap-panic application-result))
        (company-id (unwrap-panic company-id-result))
        (internship-result (map-get? internships { internship-id: (get internship-id application) }))
      )
      (asserts! (is-some internship-result) err-not-found)
      
      (let ((internship (unwrap-panic internship-result)))
        (asserts! (is-eq (get company-id internship) company-id) err-unauthorized)
        (asserts! (or (is-eq new-status "accepted") (is-eq new-status "rejected")) err-invalid-input)
        
        (map-set applications
          { application-id: application-id }
          (merge application {
            status: new-status,
            reviewed-at: (some stacks-block-height),
            start-date: start-date,
            end-date: end-date
          })
        )
        
        (ok true)
      )
    )
  )
)

;; Issue Certificate
(define-public (issue-certificate
  (application-id uint)
  (performance-rating uint)
  (skills-gained (string-ascii 300))
)
  (let 
    (
      (certificate-id (get-next-certificate-id))
      (application-result (map-get? applications { application-id: application-id }))
      (company-id-result (map-get? principal-to-company tx-sender))
    )
    (asserts! (is-some application-result) err-application-not-found)
    (asserts! (is-some company-id-result) err-unauthorized)
    (asserts! (is-valid-rating performance-rating) err-invalid-rating)
    
    (let 
      (
        (application (unwrap-panic application-result))
        (company-id (unwrap-panic company-id-result))
        (internship-result (map-get? internships { internship-id: (get internship-id application) }))
      )
      (asserts! (is-some internship-result) err-not-found)
      (asserts! (is-eq (get status application) "accepted") err-invalid-status)
      
      (let ((internship (unwrap-panic internship-result)))
        (asserts! (is-eq (get company-id internship) company-id) err-unauthorized)
        
        (map-set certificates
          { certificate-id: certificate-id }
          {
            application-id: application-id,
            student-id: (get student-id application),
            company-id: company-id,
            internship-title: (get title internship),
            completion-date: stacks-block-height,
            performance-rating: performance-rating,
            skills-gained: skills-gained,
            verified: true,
            issued-at: stacks-block-height
          }
        )
        
        (ok certificate-id)
      )
    )
  )
)

;; Rate Company
(define-public (rate-company
  (company-id uint)
  (rating uint)
  (comment (string-ascii 200))
)
  (let 
    (
      (company-result (map-get? companies { company-id: company-id }))
      (existing-rating (map-get? company-ratings { company-id: company-id, rater: tx-sender }))
    )
    (asserts! (is-some company-result) err-not-found)
    (asserts! (is-valid-rating rating) err-invalid-rating)
    (asserts! (is-none existing-rating) err-already-exists)
    
    (let ((company (unwrap-panic company-result)))
      (map-set company-ratings
        { company-id: company-id, rater: tx-sender }
        { rating: rating, comment: comment }
      )
      
      (let 
        (
          (new-average (calculate-average-rating (get rating company) (get total-ratings company) rating))
          (new-total (+ (get total-ratings company) u1))
        )
        (map-set companies
          { company-id: company-id }
          (merge company {
            rating: new-average,
            total-ratings: new-total
          })
        )
        
        (ok true)
      )
    )
  )
)

;; Rate Student
(define-public (rate-student
  (student-id uint)
  (rating uint)
  (comment (string-ascii 200))
)
  (let 
    (
      (student-result (map-get? students { student-id: student-id }))
      (existing-rating (map-get? student-ratings { student-id: student-id, rater: tx-sender }))
      (company-id-result (map-get? principal-to-company tx-sender))
    )
    (asserts! (is-some student-result) err-not-found)
    (asserts! (is-some company-id-result) err-unauthorized)
    (asserts! (is-valid-rating rating) err-invalid-rating)
    (asserts! (is-none existing-rating) err-already-exists)
    
    (let ((student (unwrap-panic student-result)))
      (map-set student-ratings
        { student-id: student-id, rater: tx-sender }
        { rating: rating, comment: comment }
      )
      
      (let 
        (
          (new-average (calculate-average-rating (get rating student) (get total-ratings student) rating))
          (new-total (+ (get total-ratings student) u1))
        )
        (map-set students
          { student-id: student-id }
          (merge student {
            rating: new-average,
            total-ratings: new-total
          })
        )
        
        (ok true)
      )
    )
  )
)

;; Read-only functions

(define-read-only (get-company (company-id uint))
  (map-get? companies { company-id: company-id })
)

(define-read-only (get-student (student-id uint))
  (map-get? students { student-id: student-id })
)

(define-read-only (get-internship (internship-id uint))
  (map-get? internships { internship-id: internship-id })
)

(define-read-only (get-application (application-id uint))
  (map-get? applications { application-id: application-id })
)

(define-read-only (get-certificate (certificate-id uint))
  (map-get? certificates { certificate-id: certificate-id })
)

(define-read-only (get-company-by-principal (owner principal))
  (match (map-get? principal-to-company owner)
    company-id (map-get? companies { company-id: company-id })
    none
  )
)

(define-read-only (get-student-by-principal (owner principal))
  (match (map-get? principal-to-student owner)
    student-id (map-get? students { student-id: student-id })
    none
  )
)

(define-read-only (get-total-companies)
  (var-get company-counter)
)

(define-read-only (get-total-students)
  (var-get student-counter)
)

(define-read-only (get-total-internships)
  (var-get internship-counter)
)

(define-read-only (get-total-applications)
  (var-get application-counter)
)

(define-read-only (get-total-certificates)
  (var-get certificate-counter)
)
