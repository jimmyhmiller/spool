; A compiled getstatic must observe changes to the library registration,
; even if the caller still holds a reference to the first value.
(import fixture.Builtins)
(let [root java.util.Locale/ROOT
      us java.util.Locale/US]
  (dotimes [_ 2048] (assert (identical? root (Builtins/root))))
  (__register-class-statics! "java.util.Locale" {"ROOT" us})
  (dotimes [_ 2048] (assert (identical? us (Builtins/root))))
  (__register-class-statics! "java.util.Locale" {"ROOT" nil})
  (assert (nil? (Builtins/root)))
  (__register-class-statics! "java.util.Locale" {"ROOT" root})
  (assert (identical? root (Builtins/root))))
