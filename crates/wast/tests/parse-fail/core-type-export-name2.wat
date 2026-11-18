;; Core instances cannot export types, so resolving a `(core type $i "t")`
;; reference through a core instance export must be an error, not a panic.
(component
  (core module $m)
  (core instance $i (instantiate $m))
  (core func (canon thread.spawn-ref (core type $i "t")))
)
