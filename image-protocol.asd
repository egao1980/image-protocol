(defsystem "image-protocol"
  :version "0.5.0"
  :description "CLOS image decoding/encoding protocol for cl-stack: pixels, limits, sniffing, conversion, orientation, editing operations, multi-backend dispatch, a backend hook for native resizing"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("bordeaux-threads" (:version "buffer-protocol" "0.1.0"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "types")
               (:file "limits")
               (:file "sniff")
               (:file "peek")
               (:file "convert")
               (:file "exif")
               (:file "registry")
               (:file "ops")
               (:file "api"))
  :in-order-to ((test-op (test-op "image-protocol/tests"))))

(defsystem "image-protocol/tests"
  :depends-on ("image-protocol" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "mock-backend")
               (:file "core-test")
               (:file "api-test")
               (:file "icon-test")
               (:file "ops-test")
               (:file "parity-test")
               (:file "resize-hook-test")
               (:static-file "pillow-parity.sexp"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
