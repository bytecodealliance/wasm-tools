(module
  (func (export "f")
    (block $l
      (try_table (catch_all $l))
    )
  )
)
