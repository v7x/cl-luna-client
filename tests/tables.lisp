(in-package #:luna)

(defun test-tables ()
  (flet ((check (expected &rest args)
           (let* ((result (apply #'make-result args))
                  (output (with-output-to-string (out) (render-result result out))))
             (assert (string= expected output)))))
    (check "+------------+
|   Nodes    |
+------+-----+
| Name |  ID |
+------+-----+
|  界  | 123 |
| Bob  |  2  |
+------+-----+
"          :view :table :title "Nodes" :fields '("Name" "ID")
           :rows '(("界" 123) ("Bob" 2)))
    (check "+---------------+
| << Monitor >> |
+-----+---------+
| A   | B       |
+-----+---------+
| x   | 22      |
+-----+---------+
"          :view :table :title "<< Monitor >>" :fields '("A" "B") :rows '(("x" 22)))
    (check "+------+-------+
| Name | False |
+------+-------+
| Info | x     |
|      | é     |
+------+-------+
"          :view :vertical :fields '("Name" "Info") :dividers '("Name" "Info")
           :rows '(:false "x
é"))
    (check "+---+---+------+
| x | y | None |
+---+---+------+
"          :view :vertical :fields '(("x" "y")) :rows '(:null))
    (check "+----+
| id |
+----+
+----+
"          :view :table :fields '("id"))
    (check "names:
a,b
{
  \"ok\": true
}
"          :view :sections :data (obj "ignored" t)
           :rows (list (message-result "names:") (make-result :view :silent)
                       (make-result :view :csv :rows '("a" "b"))
                       (make-result :view :json :data (obj "ok" t)))))
  (let* ((marker "synthetic-render-secret-9bc1")
         (nested (obj "name" "metadata" "Proxy.Authorization" marker
                      "array" (vector (obj "X-Access_Tokens" marker "Set-Cookie" marker
                                           "Private-Key" marker "kept" 7))))
         (json (make-result :view :json :data nested))
         (csv (make-result :view :csv :rows (list (getv nested "array"))))
         (result (make-result :view :sections :rows (list json csv)))
         (safe (safe-result-copy result))
         (structured (result-data (first (result-rows safe))))
         (output (with-output-to-string (s) (render-result result s))))
    (assert (equal 7 (getv structured "array" 0 "kept")))
    (assert (not (getv structured "Proxy.Authorization")))
    (assert (= 1 (hash-table-count (getv structured "array" 0))))
    (assert (search "metadata" output))
    (assert (not (search marker output)))
    (assert (equal marker (getv nested "array" 0 "Private-Key"))))
  t)
