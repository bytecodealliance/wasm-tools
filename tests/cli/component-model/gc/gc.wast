;; RUN: wast --assert default --snapshot tests/snapshots %

(component binary
  "\00asm" "\0d\00\01\00"   ;; component header
  "\03\07"          ;; core type section, 7 bytes large
  "\01"             ;; 1 count
  "\00\50"          ;; sub type
  "\00"             ;; no supertypes
  "\60"             ;; function type
  "\00\00"          ;; no parameters, no results
)

;; text equivalent of above
(component (core type (sub (func))))

(component binary
  "\00asm" "\0d\00\01\00"   ;; component header
  "\03\06"          ;; core type section, 6 bytes large
  "\02"             ;; 2 count
  "\50"             ;; module type
  "\00"             ;; empty
  "\60"             ;; function type
  "\00\00"          ;; no parameters, no results
)

;; text equivalent of above
(component (core type (module)) (core type (func)))

(component binary
  "\00asm" "\0d\00\01\00"   ;; component header
  "\03\09"          ;; core type section, 9 bytes large
  "\01"             ;; 1 count
  "\50"             ;; module type
  "\01"             ;; 1 count
  "\01"             ;; core type in module
  "\50"             ;; sub type
  "\00"             ;; no supertypes
  "\60"             ;; function type
  "\00\00"          ;; no parameters, no results
)

;; text equivalent of above
(component (core type (module (type (sub (func))))))

(assert_malformed
  (component binary
    "\00asm" "\0d\00\01\00"   ;; component header
    "\03\06"          ;; core type section, 6 bytes large
    "\01"             ;; 1 count
    "\50"             ;; attempted sub type, but actually a module type
    "\00"             ;; attempted zero super types, but actually empty
    "\60"             ;; function type
    "\00\00"          ;; no parameters, no results
  )
"unexpected data at the end of the section")

(assert_malformed
  (component binary
    "\00asm" "\0d\00\01\00"   ;; component header
    "\03\05"          ;; core type section, 5 bytes large
    "\01"             ;; 1 count
    "\00\60"          ;; attempted function type with invalid prefix
    "\00\00"          ;; no parameters, no results
  )
"invalid leading byte (0x60) for non-final sub type")


;; test various shapes and properties of GC types within a component
(component $C
  (core type $t1 (struct))
  (core type $t2 (array i8))
  (core type $t3 (func))
  (core type (struct
    (field $a (ref $t1))
    (field $b (ref $t2))
    (field $c (ref $t3))
  ))
  (core type $s1 (sub (struct)))
  (core type $s2 (sub final (struct)))
  (core type $s3 (sub $s1 (struct)))
  (core type $f (func (result (ref $f))))
  (core rec)
  (core rec
    (type $f1 (func (result (ref $f2))))
    (type $f2 (func (result (ref $f1))))
  )

  (core type (module
    (alias outer $C $t1 (type $t1))
    (import "x" "x" (func (result (ref $t1))))

    (type $a1 (struct (field $a (ref $t1))))
    (type $a2 (array (ref $a1)))
    (type $a3 (func (result (ref $a2))))
    (type $a4 (sub (struct)))
    (type $a5 (sub final (struct)))
    (rec)
    (rec
      (type $f1 (func (result (ref $f2))))
      (type $f2 (func (result (ref $f1))))
    )
    (type $f (func (result (ref $f))))
  ))
)

;; aliases don't work within core types
(assert_malformed
  (component quote
    "(core type $t1 (struct))"
    "(core type (module (type (sub $t1 (struct)))))"
  )
  "unknown core type: failed to find name `$t1`")

(assert_invalid
  (component $C
    (core type $t1 (struct))
    (core type (sub $t1 (struct)))
  )
  "sub type cannot have a final super type")

(assert_invalid
  (component $C
    (core type (module
      (type $t1 (struct))
      (type (sub $t1 (struct)))
    ))
  )
  "sub type cannot have a final super type")

(component
  (type $t (resource (rep i32)))
  (core func (canon resource.drop $t))
  (core module
    (type $t1 (sub (func)))
    (type (sub $t1 (func)))
  )
)

;; test components with non-mvp types
(component definition
  ;; all abstract heap types work
  (core type (func (param (ref any))))
  (core type (func (param (ref func))))
  (core type (func (param (ref extern))))
  (core type (func (param (ref exn))))
  (core type (func (param (ref noexn))))
  (core type (func (param (ref eq))))
  (core type (func (param (ref struct))))
  (core type (func (param (ref array))))
  (core type (func (param (ref nofunc))))
  (core type (func (param (ref noextern))))
  (core type (func (param (ref none))))
  (core type (func (param (ref i31))))

  ;; some shorthands work
  (core type (func (param anyref)))
  (core type (func (param eqref)))

  ;; simd types work
  (core type (func (param v128)))

  ;; types-pointing-to-types works
  (core type $t (func))
  (core type (func (param (ref $t))))
)

;; Inline type uses in module types refer to the first singular, final,
;; function type with the same signature.
(component
  (core type (module
    (type (sub (func)))
    (type (func))
    (type (func))
    (import "" "f" (func))
  ))
)

;; Recursion groups in component and instance types.
(component
  (type (component
    (core rec)
    (core rec
      (type $a (func))
      (type (struct (field (ref null $a))))
    )
  ))
  (type (instance
    (core type (func))
    (core rec (type $f (func)))
    (core type (func (param (ref $f))))
    (core type (module
      (alias outer 1 $f (type $g))
      (import "" "f" (func (type $g)))
      (import "" "g" (func))
    ))
  ))
)

;; Named types used in the globals and tables of a module type, both local and
;; outer-aliased.
(component
  (type (instance
    (core type $s (struct))
    (core type (module
      (alias outer 1 $s (type $outer))
      (type $local (struct))
      (import "" "g" (global (ref null $outer)))
      (import "" "t" (table 1 (ref null $local)))
      (export "g2" (global (mut (ref null $local))))
      (export "t2" (table 1 (ref null $outer)))
    ))
  ))
)
