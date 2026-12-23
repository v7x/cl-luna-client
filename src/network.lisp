(in-package #:luna)

(defun controller-names (client)
  "Discover controller switches for cluster change and network change."
  (let ((cluster (getv (api client :get "/config/cluster") "config" "cluster")))
    (loop for key in (keys cluster)
          when (hash-table-p (getv cluster key)) collect key)))

(defun cluster-operation (client inv)
  (let ((action (second (invocation-path inv))))
    (cond
      ((or (null action) (equal action "show"))
       (record-result (make-invocation :path '("cluster" "show") :args (invocation-args inv))
                      "cluster" (api client :get "/config/cluster") client))
      ((equal action "change")
       ;; The cluster is a singleton. NAME is a field, never part of its URL.
       (let* ((args (config-fields inv))
              (reply (call-with-prepared-fields
                      client inv "cluster" args
                      (lambda (fields)
                        (config-write client :post "/config/cluster"
                                       (obj "config" (obj "cluster" fields)) 201 204)))))
         (message-result (format nil "Cluster~@[ ~A~] is updated.~@[ ~A~]"
                                 (getv args "name") (and (truth reply) (text reply))))))
      (t (mount-operation client inv)))))

(defun network-reservations (client name)
  (let* ((data (api client :get (path "config" "network" name "_member")))
         (taken (project-document-array (getv data "config" "network" name "taken")
                                         (lambda (entry) (presentation-metadata entry '("ipaddress" "device"))))))
    (unless taken (fail "Missing reserved addresses for network ~A." name))
    (make-result :data taken :view :table
                 :title (format nil "<< Reserved IP Addresses for Network ~A >>" name)
                 :fields '("#" "IP Address" "Device Name")
                 :rows (loop for entry in (items taken) for i from 1
                             collect (list i (getv entry "ipaddress") (getv entry "device"))))))

(defun literal-ip-address-p (value)
  (and (stringp value) (<= 2 (length value) 45)
       (ignore-errors
         (if (find #\: value)
             (sb-bsd-sockets:make-inet6-address value)
             (sb-bsd-sockets:make-inet-address value)))))
(defun network-address (client name address)
  (let* ((data (api client :get (path "config" "network" name (or address "_nextfreeip"))))
         (record (getv data "config" "network" (or address name))))
    (if address
        (let ((status (getv record "status")))
          (unless (stringp status) (fail "Missing status for ~A." address))
          (message-result (format nil "~A is ~A." address
                                  (or (find status '("Available" "Free" "Taken" "Reserved" "In use" "Unavailable")
                                            :test #'string-equal)
                                      "of unknown availability"))))
        (let ((next (getv record "nextip")))
          (if (literal-ip-address-p next)
              (message-result (format nil "Next Available IP Address is ~A." next))
              (progn (warn-user "IP not available on ~A." name)
                     (make-result :view :silent)))))))

(defun network-dns (client inv)
  (let* ((action (or (third (invocation-path inv)) "list"))
         (name (arg inv "name")) (host (arg inv "host")) (ip (arg inv "ipaddress"))
         (uri (path "config" "dns" name)))
    (cond
      ((equal action "list")
       (let ((records (project-document-array (getv (api client :get uri) "config" "dns" name)
                                               (lambda (entry) (presentation-metadata entry '("host" "ipaddress"))))))
         (unless records (fail "~A is not found." name))
         (make-result :view :table :data records :fields '("#" "host" "ipaddress")
                      :title (format nil " << DNS Entries For Network ~A >>" name)
                      :rows (loop for entry in (items records) for i from 1
                                  collect (list i (or (getv entry "host") "--NA--")
                                                (or (getv entry "ipaddress") "--NA--"))))))
      ((member action '("add" "change") :test #'equal)
       ;; Add one address to a round-robin set. Only CHANGE replaces the set.
       (let* ((entry (obj "host" host "ipaddress" ip "replace" (equal action "change")))
              (body (config-envelope "dns" name (vector entry))))
         (message-result (config-write client :post uri body 201))))
      ((equal action "remove")
       (config-write client :get (path "config" "dns" name host ip "_delete") nil 204)
       (message-result (format nil "Network ~A DNS entry ~A~@[ address ~A~] is removed."
                               name host ip)))
      (t (fail "Unknown DNS operation ~A." action)))))

(defun network-route (client inv)
  (let ((action (or (third (invocation-path inv)) "list")) (name (arg inv "name")))
    (cond
      ((member action '("list" "show") :test #'equal)
       (crud client (make-invocation :path (list "route" action) :args (invocation-args inv))
             :table "route"))
      ((member action '("add" "change") :test #'equal)
       ;; Route writes are upserts without a preflight or embedded name field.
       (let* ((fields (apply #'obj
                             (loop for key in '("destination" "gateway" "metric" "device"
                                                "comment" "newname")
                                   append (list key (arg inv key)))))
              (body (config-envelope "route" name fields)))
         (multiple-value-bind (reply response)
             (config-write client :post (path "config" "route" name) body 200 201 204)
           (message-result (if (= (response-status response) 201) (text reply)
                               (format nil "Route ~A updated." name))))))
      ((equal action "remove")
       (config-write client :get (path "config" "route" name "_delete") nil 204)
       (message-result (format nil "Route ~A is removed." name)))
      (t (fail "Unknown route operation ~A." action)))))

(defun network-operation (client inv)
  (let ((action (second (invocation-path inv))) (name (arg inv "name")))
    (cond ((equal action "dns") (network-dns client inv))
          ((equal action "route") (network-route client inv))
          ((equal action "reserve") (network-reservations client name))
          ((equal action "ipinfo")
           (let ((address (arg inv "ipaddress")))
             (unless (literal-ip-address-p address) (usage-error "Expected a literal IP address"))
             (network-address client name address)))
          ((equal action "nextip") (network-address client name nil))
          (t (crud client inv)))))

(register-handler "network" #'network-operation)
(register-handler "cluster" #'cluster-operation)
(register-handler "cloud" (lambda (client inv) (crud client inv)))
