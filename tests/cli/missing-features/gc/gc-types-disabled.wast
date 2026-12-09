;; RUN: wast --assert default --snapshot tests/snapshots % -f=-gc-types

(assert_invalid
  (module
    (type (func (result externref)))
  )
  "gc types are disallowed")

(assert_invalid
  (module
    (type (func (result (ref any))))
  )
  "gc types are disallowed")

(module
  (table 1 funcref)
)

(module
  (type $t (func))
  (table 1 (ref null $t))
)

(assert_invalid
  (module
    (type (array i8))
  )
  "cannot define array types")

(assert_invalid
  (module
    (type (struct))
  )
  "cannot define struct types")

;; The i31 instructions produce or consume `i31ref` values without naming the
;; type in an immediate, so they must be rejected explicitly.
(assert_invalid
  (module
    (func (drop (ref.i31 (i32.const 0))))
  )
  "gc types are disallowed")

(assert_invalid
  (module
    (func (result i32) (i31.get_s (ref.i31 (i32.const 3))))
  )
  "gc types are disallowed")

(assert_invalid
  (module
    (func (result i32) unreachable i31.get_s)
  )
  "gc types are disallowed")

(assert_invalid
  (module
    (func (result i32) unreachable i31.get_u)
  )
  "gc types are disallowed")
