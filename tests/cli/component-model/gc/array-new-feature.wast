;; RUN: wast --assert default --snapshot tests/snapshots % -f gc

(assert_invalid
  (component
    (core type $a (array i8))
    (core func (canon array.new-array $a $a)))
  "`array.new-array` requires the component model GC feature")

(assert_invalid
  (component
    (core type $a (array i8))
    (core func (canon array.new-memory $a 0)))
  "`array.new-memory` requires the component model GC feature")

(assert_invalid
  (component
    (core type $a (array anyref))
    (core func (canon array.new-table $a 0)))
  "`array.new-table` requires the component model GC feature")
