;; Export only declarative class data. Method implementations are native.
(lazy-shims-load-all!)
(set! out (open-file-output-port (getenv "CLJ_NATIVE_CLASSES") (file-options no-fail)))
(set! strings (make-hashtable string-hash string=?))
(put-bytevector out (string->utf8 "CCIR1"))
(define (keys table) (list-sort string<? (vector->list (hashtable-keys table))))
(define (rows table)
  (apply jolt-vector
    (map (lambda (k)
           (let ((v (hashtable-ref table k #f)))
             (jolt-vector k (if (list? v) (apply jolt-vector v) v))))
         (keys table))))
(encode (rows jvm-class-parents))
(encode (rows class-hint-table))
(encode (rows method-overload-entries))
;; Capture visibility, abstract/final/enum bits, and all JDK interfaces
;; (including interfaces that have no registered host method).
(define class-modifiers (make-hashtable string-hash string=?))
(for-each
  (lambda (tbl)
    (for-each (lambda (k) (hashtable-set! class-modifiers k (jch-modifiers k))) (keys tbl)))
  (list jvm-class-parents jch-interface-set jdk-public-interfaces jch-final-set
        jch-abstract-set jch-enum-set jch-visibility-tbl))
(encode (rows class-modifiers))
(encode (apply jolt-vector
  (map (lambda (k)
         (jolt-vector k (bitwise-and #x3f (procedure-arity-mask (hashtable-ref class-ctors-tbl k #f)))))
       (keys class-ctors-tbl))))
(define sig-count 0)
(for-each
 (lambda (name)
   (for-each
     (lambda (sig)
       (u 1) (text name) (text (vector-ref sig 0)) (encode (vector-ref sig 1))
       (encode (apply jolt-vector (vector-ref sig 2))) (encode (or (vector-ref sig 3) jolt-nil))
       (set! sig-count (+ 1 sig-count)))
     (hashtable-ref method-sigs-tbl name '())))
 (keys method-sigs-tbl))
(u 0)
(close-port out)
(fprintf (current-error-port) "exported ~a classes, ~a method signatures, ~a overloads\n"
  (hashtable-size jvm-class-parents) sig-count (hashtable-size method-overload-entries))
