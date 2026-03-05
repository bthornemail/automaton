#lang racket/base

;; Simple NLP (No WordNet dependency)
;; Keyword to dimension mapping

(provide
 extract-keywords
 map-word-to-dimension
 map-word-to-semantic-field)

;; Dimension mappings
(define dimension-mappings
  (hash "topology" "0D"
        "identity" "0D"
        "point" "0D"
        "temporal" "1D"
        "time" "1D"
        "successor" "1D"
        "structure" "2D"
        "spatial" "2D"
        "pair" "2D"
        "algebraic" "3D"
        "addition" "3D"
        "multiplication" "3D"
        "network" "4D"
        "spacetime" "4D"
        "internet" "4D"
        "consensus" "5D"
        "blockchain" "5D"
        "ledger" "5D"
        "intelligence" "6D"
        "ai" "6D"
        "neural" "6D"
        "quantum" "7D"
        "superposition" "7D"
        "entanglement" "7D"))

;; Semantic field mappings
(define semantic-fields
  (hash "network" "network-identity"
        "peer" "network-identity"
        "identity" "network-identity"
        "crypto" "cryptography"
        "encryption" "cryptography"
        "key" "cryptography"
        "template" "code-generation"
        "code" "code-generation"
        "function" "code-generation"
        "document" "documentation"
        "guide" "documentation"
        "readme" "documentation"))

;; Extract keywords
(define (extract-keywords text)
  (let ((words (string-split (string-downcase text) #px"[^a-zA-Z0-9]+")))
    (filter (lambda (w) (> (string-length w) 2))
            (for/list ([word words])
              (hash 'word word
                    'dimension (map-word-to-dimension word)
                    'semantic-field (map-word-to-semantic-field word))))))

;; Map word to dimension
(define (map-word-to-dimension word)
  (hash-ref dimension-mappings word #f))

;; Map word to semantic field
(define (map-word-to-semantic-field word)
  (hash-ref semantic-fields word #f))

