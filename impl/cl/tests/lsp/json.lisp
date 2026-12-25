(in-package #:castam-tests)

(in-suite castam-unit-tests)

(test lsp-json-parse-values
  (let ((value (castam::json-parse-string
                " {\"name\": \"Castam\", \"count\": 42, \"ok\": true, \"none\": null, \"items\": [1, 2.5, false]} ")))
    (is (castam::json-object-p value))
    (is (equal "Castam" (castam::json-object-get value "name")))
    (is (= 42 (castam::json-object-get value "count")))
    (is (eq :true (castam::json-object-get value "ok")))
    (is (eq :null (castam::json-object-get value "none")))
    (let ((items (castam::json-object-get value "items")))
      (is (castam::json-array-p items))
      (is (equal '(1 2.5d0 :false)
                 (castam::json-array-items items)))))
  (is (eq :null (castam::json-parse-string "null")))
  (is (eq :true (castam::json-parse-string "true")))
  (is (eq :false (castam::json-parse-string "false")))
  (is (= -12 (castam::json-parse-string "-12")))
  (is (= 0 (castam::json-parse-string "0")))
  (is (= 1.5d0 (castam::json-parse-string "1.5")))
  (is (= 100.0d0 (castam::json-parse-string "1e2")))
  (is (castam::json-object-p (castam::json-parse-string "{}")))
  (is (castam::json-array-p (castam::json-parse-string "[]"))))

(test lsp-json-parse-strings-and-errors
  (is (equal (format nil "line~%line~Ctab \"quote\" \\ slash /" #\Tab)
             (castam::json-parse-string
              "\"line\\nline\\ttab \\\"quote\\\" \\\\ slash \\/\"")))
  (is (equal "A" (castam::json-parse-string "\"\\u0041\"")))
  (is (equal "😀"
             (castam::json-parse-string "\"\\uD83D\\uDE00\"")))
  (dolist (source (list "" "{" "{\"a\":}" "[1,]" "tru" "01" "1."
                       "\"\\uD800\"" (format nil "\"line~%break\"")
                       "1 2"))
    (signals castam::json-parse-error
      (castam::json-parse-string source))))

(test lsp-json-stringify-and-roundtrip
  (let ((value
          (castam::make-json-object
           :members
           (list (cons "message" "你好 😀")
                 (cons "ok" :true)
                 (cons "none" :null)
                 (cons "numbers"
                       (castam::make-json-array
                        :items (list 1 -2 3.5d0)))
                 (cons "escaped" (format nil "a\"b\\c~%"))))))
    (let ((text (castam::json-stringify value)))
      (is (search "\"message\":\"你好 😀\"" text))
      (is (search "\"ok\":true" text))
      (is (search "\"none\":null" text))
      (is (search "\"escaped\":\"a\\\"b\\\\c\\n\"" text))
      (let ((parsed (castam::json-parse-string text)))
        (is (equal "你好 😀"
                   (castam::json-object-get parsed "message")))
        (is (eq :true (castam::json-object-get parsed "ok")))
        (is (equal '(1 -2 3.5d0)
                   (castam::json-array-items
                    (castam::json-object-get parsed "numbers")))))))
  (signals error (castam::json-stringify (list 1 2))))
