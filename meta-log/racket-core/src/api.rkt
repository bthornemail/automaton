#lang racket/base

;; Meta-Log Racket Core - Public API
;; Provides unified interface to all meta-log functionality

(require "core/algorithms/unified-pipeline.rkt"
         "core/m-expression.rkt"
         "core/s-expression.rkt"
         "core/prolog-engine.rkt"
         "core/datalog-engine.rkt"
         "core/m-s-compiler.rkt"
         "substrate/runtime.rkt"
         "substrate/canvasl.rkt"
         "physics/quantum.rkt"
         "physics/gr.rkt"
         "topology/hopf.rkt")

(provide
 ;; Core algorithms
 compute-h1-from-source
 compute-h1-from-source-detailed
 pipeline-result?
 pipeline-result-h1-value
 pipeline-result-h1
 pipeline-result-beta0
 pipeline-result-beta1
 pipeline-result-num-bindings
 pipeline-result-num-simplices0
 pipeline-result-num-simplices1
 pipeline-result-num-simplices2
 pipeline-result-success
 pipeline-result-error-message
 pipeline-result-error
 
 ;; M/S-expressions
 m-expr
 m-expr?
 m-expr-op
 m-expr-args
 parse-m-expr
 m-expr->string
 s-expr
 s-expr?
 s-expr-type
 s-expr-data
 make-s-expr
 execute-s-expr
 compile-m->s
 validate-m-expr
 
 ;; Prolog/Datalog
 fact
 rule
 query-prolog
 assert-fact!
 define-rule
 datalog-fixpoint
 
 ;; Substrate
 substrate-create-memory
 substrate-get-memory
 canvasl-parse-file
 canvasl-write-file
 
 ;; Physics
 make-quantum-state
 quantum-to-cbs
 einstein-equations
 compute-ricci
 
 ;; Topology
 hopf-fibration-s1-s3-s2
 hopf-fibration-s3-s7-s4
 hopf-fibration-s7-s15-s8)
