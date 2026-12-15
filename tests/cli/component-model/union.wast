;; RUN: wast % --assert default --snapshot tests/snapshots -f cm-unions

;; union with all distinguishable kinds
(component
  (type $o (record (field "a" u32)))
  (import "o" (type $o' (eq $o)))
  (import "r" (type $r (sub resource)))
  (type $u (union
    (case "num" u32)
    (case "str" string)
    (case "list" (list u8))
    (case "obj" $o')
    (case "res" (own $r))
  ))
  (import "u" (type $u' (eq $u)))
  (import "f" (func (param "x" $u') (result $u')))
)

;; lifting a function that uses a union
(component
  (core module $m
    (memory (export "memory") 1)
    (func (export "f") (param i32 i32 i32) (result i32) unreachable)
    (func (export "realloc") (param i32 i32 i32 i32) (result i32) unreachable)
  )
  (core instance $i (instantiate $m))
  (type $u (union (case "num" u32) (case "str" string)))
  (export $u' "u" (type $u))
  (func (export "f") (param "x" $u') (result $u')
    (canon lift (core func $i "f") (memory (core memory $i "memory")) (realloc (core func $i "realloc")))
  )
)

;; numbers are numeric
(assert_invalid
  (component (type (union (case "a" u32) (case "b" f64))))
  "union cases are not distinguishable"
)

;; bool is numeric
(assert_invalid
  (component (type (union (case "a" u32) (case "b" bool))))
  "union cases are not distinguishable"
)

;; chars are both numeric and string
(assert_invalid
  (component (type (union (case "a" char) (case "b" s32))))
  "union cases are not distinguishable"
)
(assert_invalid
  (component (type (union (case "a" char) (case "b" string))))
  "union cases are not distinguishable"
)

;; enums are both numeric and string
(assert_invalid
  (component
    (type $e (enum "foo" "bar"))
    (type (union (case "a" $e) (case "b" s64)))
  )
  "union cases are not distinguishable"
)
(assert_invalid
  (component
    (type $e (enum "foo" "bar"))
    (type (union (case "a" $e) (case "b" string)))
  )
  "union cases are not distinguishable"
)
(assert_invalid
  (component
    (type $e (enum "foo" "bar"))
    (type (union (case "a" $e) (case "b" char)))
  )
  "union cases are not distinguishable"
)

;; flags are both numeric and object
(component
  (type $f (flags "x" "y"))
  (type (union (case "a" $f) (case "b" string)))
)
(assert_invalid
  (component
    (type $f (flags "x" "y"))
    (type (union (case "a" $f) (case "b" f32)))
  )
  "union cases are not distinguishable"
)
(assert_invalid
  (component
    (type $f (flags "x" "y"))
    (type $r (record (field "a" string)))
    (type (union (case "a" $f) (case "b" $r)))
  )
  "union cases are not distinguishable"
)

;; distinct imported resources are distinguishable
(component
  (import "r1" (type $r1 (sub resource)))
  (import "r2" (type $r2 (sub resource)))
  (type (union (case "a" (own $r1)) (case "b" (own $r2))))
)

;; resources are indistinguishable from themselves
(assert_invalid
  (component
    (import "r" (type $r (sub resource)))
    (type (union (case "a" (own $r)) (case "b" (own $r))))
  )
  "union cases are not distinguishable"
)

;; eq resources are not distinguishable
(assert_invalid
  (component
    (import "r1" (type $r1 (sub resource)))
    (import "r2" (type $r2 (eq $r1)))
    (type (union (case "a" (own $r1)) (case "b" (own $r2))))
  )
  "union cases are not distinguishable"
)

;; types not allowed as union cases
(assert_invalid
  (component
    (type $u1 (union (case "a" u32)))
    (type $u2 (union (case "a" $u1)))
  )
  "union case `a` cannot have a `union` type"
)
(assert_invalid
  (component
    (type $u (union (case "a" (option u32))))
  )
  "union case `a` cannot have a `option` type"
)
(assert_invalid
  (component
    (type $u (union (case "a" (result u32))))
  )
  "union case `a` cannot have a `result` type"
)
