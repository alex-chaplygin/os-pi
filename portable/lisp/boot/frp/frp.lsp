(defclass frp-event () (value reactions connections))

(defmethod emit ((self frp-event) value)
  "Сохраняет значение, вызывает реакции и передаёт значение по связям.
   При nil вызываются только внутренние связи."
  (frp-event-set-value self value)
  (let ((notify #'(lambda (handler) (funcall handler value))))
    (when value
      (app notify (frp-event-reactions self)))
    (app notify (frp-event-connections self))))

(defmethod frp-add-reaction ((self frp-event) handler)
  "Добавляет реакцию handler, не вызывая её сразу, и возвращает поток self"
  (frp-event-set-reactions self
                           (append (frp-event-reactions self) (list handler)))
  self)

(defmethod frp-connect ((self frp-event) handler)
  "Добавляет внутреннюю связь handler в конец списка и возвращает поток self"
  (frp-event-set-connections self
                             (append (frp-event-connections self) (list handler)))
  self)

(defclass frp-map-event frp-event ())

(defmethod frp-compute-value ((self frp-map-event) incoming operation)
  "Преобразует входное значение incoming функцией operation и передаёт результат.
   При входном nil передаёт nil без вызова operation."
  (emit self (if incoming (funcall operation incoming) nil)))

(defclass frp-filter-event frp-event ())

(defmethod frp-compute-value ((self frp-filter-event) incoming operation)
  "Передаёт incoming, если предикат operation выполнен, иначе передаёт nil.
   При входном nil предикат не вызывается."
  (emit self (if (and incoming (funcall operation incoming)) incoming nil)))

(defclass frp-combine-event frp-event (left right))

(defmethod frp-compute-combination ((self frp-combine-event) operation)
  "Вычисляет результат operation от left и right в этом порядке.
   Если хотя бы один вход равен nil, передаёт nil без вычисления."
  (let ((left (frp-combine-event-left self))
        (right (frp-combine-event-right self)))
    (emit self (if (and left right) (funcall operation left right) nil))))

(defclass frp-and-event frp-event (left right))

(defmethod frp-compute ((self frp-and-event))
  "Передаёт t, если оба значения отличны от nil, иначе передаёт nil"
  (emit self (and (frp-and-event-left self) (frp-and-event-right self) t)))

(defclass frp-or-event frp-event (left right))

(defmethod frp-compute ((self frp-or-event))
  "Передаёт left, если оно отлично от nil, иначе передаёт right"
  (let ((left (frp-or-event-left self)))
    (emit self (if left left (frp-or-event-right self)))))

(defun frp-streamp (stream)
  "Проверяет форму объекта перед обращением к полям потока"
  (and (arrayp stream)
       (> (array-size stream) +class-id+)
       (let ((class-id (aref stream +class-id+)))
         (and (integerp class-id)
              (>= class-id 0)
              (< class-id *last-class*)
              (frp-eventp stream)
              (= (array-size stream) (++ (get-slots-count class-id)))))))

(defun frp-event (&rest initial-values)
  "Создаёт источник с указанным начальным значением или nil"
  (when (and initial-values (cdr initial-values))
    (error "frp-event: expected zero or one argument"))
  (make-frp-event (if initial-values (car initial-values) nil) nil nil))

(defun frp-emit (stream value)
  "Передаёт внешнее значение в источник и возвращает его после обработки"
  (unless (and (frp-streamp stream)
               (= (aref stream +class-id+) (get-class-id 'frp-event)))
    (error "frp-emit: expected a source"))
  (emit stream value)
  value)

(defun frp-react (stream handler)
  "Подписывает обработчик одного аргумента и возвращает поток"
  (unless (frp-streamp stream)
    (error "frp-react: expected a stream"))
  (unless (functionp handler)
    (error "frp-react: expected a function"))
  (frp-add-reaction stream handler))

(defun frp-connect-value* (stream result operation)
  "Вычисляет начальное значение комбинатора и подключает его к одному входу"
  (frp-compute-value result (frp-event-value stream) operation)
  (frp-connect stream
               #'(lambda (value)
                   (frp-compute-value result value operation)))
  result)

(defun frp-map-one* (stream operation)
  "Создаёт одновходовый map и подключает его к потоку stream"
  (unless (frp-streamp stream)
    (error "frp-map: expected a stream"))
  (unless (functionp operation)
    (error "frp-map: expected a function"))
  (frp-connect-value* stream (make-frp-map-event nil nil nil) operation))

(defun frp-map-two* (left right operation)
  "Создаёт двухвходовый map и подключает его сначала к left, затем к right"
  (unless (and (frp-streamp left) (frp-streamp right))
    (error "frp-map: expected a stream"))
  (unless (functionp operation)
    (error "frp-map: expected a function"))
  (let ((result (make-frp-combine-event nil nil nil
                                        (frp-event-value left)
                                        (frp-event-value right))))
    (frp-compute-combination result operation)
    (frp-connect left
                 #'(lambda (value)
                     (frp-combine-event-set-left result value)
                     (frp-compute-combination result operation)))
    (frp-connect right
                 #'(lambda (value)
                     (frp-combine-event-set-right result value)
                     (frp-compute-combination result operation)))
    result))

(defun frp-map (input &rest args)
  "Создаёт поток, преобразующий значения одного или двух входов"
  "(frp-map stream operation) или (frp-map left right operation)"
  (let ((count (list-length args)))
    (case count
      (1 (frp-map-one* input (car args)))
      (2 (frp-map-two* input (car args) (cadr args)))
      (otherwise (error "frp-map: expected one or two inputs and a function")))))

(defun frp-filter (stream predicate)
  "Передаёт значения, удовлетворяющие предикату, и сбрасывает остальные в nil"
  (unless (frp-streamp stream)
    (error "frp-filter: expected a stream"))
  (unless (functionp predicate)
    (error "frp-filter: expected a function"))
  (frp-connect-value* stream (make-frp-filter-event nil nil nil) predicate))

(defun frp-and (left right)
  "Создаёт поток со значением t, когда оба входа активны"
  (unless (and (frp-streamp left) (frp-streamp right))
    (error "frp-and: expected a stream"))
  (let ((result (make-frp-and-event nil nil nil
                                    (frp-event-value left)
                                    (frp-event-value right))))
    (frp-compute result)
    (frp-connect left
                 #'(lambda (value)
                     (frp-and-event-set-left result value)
                     (frp-compute result)))
    (frp-connect right
                 #'(lambda (value)
                     (frp-and-event-set-right result value)
                     (frp-compute result)))
    result))

(defun frp-or (left right)
  "Создаёт поток со значением левого активного входа или значением правого"
  (unless (and (frp-streamp left) (frp-streamp right))
    (error "frp-or: expected a stream"))
  (let ((result (make-frp-or-event nil nil nil
                                   (frp-event-value left)
                                   (frp-event-value right))))
    (frp-compute result)
    (frp-connect left
                 #'(lambda (value)
                     (frp-or-event-set-left result value)
                     (frp-compute result)))
    (frp-connect right
                 #'(lambda (value)
                     (frp-or-event-set-right result value)
                     (frp-compute result)))
    result))
