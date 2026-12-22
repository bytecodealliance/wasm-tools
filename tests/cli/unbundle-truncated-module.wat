;; FAIL: component unbundle --module-dir %tmpdir --wat %

;; The nested core module claims to be 20000 bytes large, which is both larger
;; than the default `--threshold` and larger than the component itself.
(component binary
  "\00asm" "\0d\00\01\00"   ;; component header
  "\01\a0\9c\01"            ;; core module section, 20000 bytes
  "\00asm" "\01\00\00\00"   ;; core module header
)
