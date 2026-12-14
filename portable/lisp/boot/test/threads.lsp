

(setq *data* 0)

(defun produce ()
  (for i 0 10
       (when (= 0 (% i 2)) 1)              
       (setq *data* i)
       (thread-yield)))


(thread-spawn #'produce)

(for i 0 10
     (print *data*)
     (thread-yield))

;; Состояния потоков: PAUSED наблюдаем у потока, стоящего на семафоре,
;; FREE - у завершившегося. Приостановка/возобновление - внутренние
;; механизмы: блокировка происходит только через sem-wait
(setq *gate* (sem-create 0))
(setq waiter (thread-spawn #'(lambda () (sem-wait *gate*))))
(thread-yield)                                ;; waiter паркуется на семафоре
(print "waiter:" (thread-state waiter))       ;; PAUSED
(sem-signal *gate*)                           ;; прямой сигнал: будит waiter
(thread-yield)                                ;; waiter дорабатывает и завершается
(print "waiter:" (thread-state waiter))       ;; FREE

;; Семафоры: producer/consumer через семафор с нулевым счетчиком
(setq *data* 0)
(setq *sem* (sem-create 0))
(thread-spawn #'(lambda ()
                  (for i 1 6
                       (setq *data* (* i 10))
                       (sem-signal *sem*)
                       (thread-yield))))
;; Главный поток блокируется на sem-wait, пока producer не просигналит
(for i 1 6
     (sem-wait *sem*)
     (print "got" *data*))
;; Даем producer завершить цикл и поток
(thread-yield)

;; Мьютексы: макрос mutex захватывает мьютекс на время тела.
;; Секция целиком принадлежит владельцу: B начнет только после освобождения A
(setq *m* (mutex-create))
(thread-spawn #'(lambda ()
                  (mutex *m*
                    (for i 1 4 (print "A" i) (thread-yield)))))
(thread-spawn #'(lambda ()
                  (mutex *m*
                    (for i 1 4 (print "B" i) (thread-yield)))))
;; Драйвер: все переключения происходят через уступки главного потока
(for i 0 10
     (thread-yield))

;; Владение: освобождать мьютекс может только владелец
(setq *m2* (mutex-create))
(setq holder (thread-spawn #'(lambda ()
                               (mutex *m2*
                                 (thread-yield)     ;; держит m2, уступает
                                 (print "held")))))
(thread-yield)               ;; holder захватывает m2 и уступает
(mutex-unlock *m2*)          ;; главный не владелец: ошибка "not owner"
(thread-yield)               ;; holder дорабатывает и освобождает
(print "m2:" (mutex-owner *m2*))

;; Рекурсивный захват тем же потоком - ошибка
(setq *m3* (mutex-create))
(mutex-lock *m3*)            ;; главный захватывает свободный мьютекс
(mutex-lock *m3*)            ;; повторный захват: ошибка "recursive lock"
(mutex-unlock *m3*)          ;; владелец освобождает корректно
(print "m3:" (mutex-owner *m3*))

;; Мертвый ждущий: завершение потока само отцепляет его от очереди
;; семафора, поэтому сигнал не падает с ошибкой, а копит разрешение
(setq *sem2* (sem-create 0))
(setq dead-waiter (thread-spawn #'(lambda () (sem-wait *sem2*))))
(thread-yield)          ;; работник паркуется на семафоре
(thread-kill dead-waiter)
(sem-signal *sem2*)     ;; очередь пуста: разрешение копится, ошибки нет
(sem-wait *sem2*)       ;; забираем накопленное немедленно, без блокировки
(print "dead-waiter: ok")


