;; Библиотека потоков и мьютексов.
;;
;; Примитивы потоков и семафоров реализованы на C (threads.c) и доступны
;; без загрузки этой библиотеки:
;;
;;   (thread-spawn <fun>), (thread-yield), (thread-kill <id>),
;;   (thread-id), (thread-state <id>)
;;   (sem-create <count>), (sem-wait <sem>), (sem-signal <sem>)
;;
;; Приостановка и возобновление потоков (thread-pause, thread-resume)
;; - внутренние механизмы планировщика, из Lisp недоступны: потоки
;; блокируются только на семафорах.

;; Мьютексы - тонкая обертка над одноместным семафором с отслеживанием
;; владельца. Мьютекс: (MUTEX <id семафора> <id потока-владельца | nil>).
;; Владелец записывается после захвата (между возвратом sem-wait и записью
;; уступки не происходит - кооперативная многозадачность атомарна).

(defun mutex-create ()
  "Создает свободный мьютекс"
  (list 'MUTEX (sem-create 1) nil))

(defun mutex-owner (mutex)
  "Идентификатор потока-владельца или nil, если мьютекс свободен"
  (caddr mutex))

(defun mutex-lock (mutex)
  "Захватывает мьютекс текущим потоком, блокируя до освобождения"
  (let ((owner (mutex-owner mutex)))
    (when (and owner (= owner (thread-id)))
      (error "mutex-lock: recursive lock")))
  (sem-wait (cadr mutex))
  (rplaca (cddr mutex) (thread-id)))

(defun mutex-unlock (mutex)
  "Освобождает мьютекс; только поток-владелец может освободить"
  (let ((owner (mutex-owner mutex)))
    (unless (and owner (= owner (thread-id)))
      (error "mutex-unlock: not owner")))
  (rplaca (cddr mutex) nil)
  (sem-signal (cadr mutex)))

(defmacro mutex (m &rest body)
  "Захватывает мьютекс m на время выполнения body, затем освобождает"
  "Возвращает значение последней формы body"
  (let ((lock (gensym))
	(res (gensym)))
    `(let ((,lock ,m))
       (mutex-lock ,lock)
       (let ((,res (progn ,@body)))
	 (mutex-unlock ,lock)
	 ,res))))
