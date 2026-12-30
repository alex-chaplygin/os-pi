(defvar *terminal-buffer*)
(defvar *terminal-trie*)

(defconst +key-backspace+ 0x0e)
(defconst +crtc-index+ 0x3d4)
(defconst +crtc-data+ 0x3d5)
(defconst +cursor-high+ 0x0e)
(defconst +cursor-low+ 0x0f)
(defconst +terminal-prompt+ "> ")
(defconst +terminal-redraw-cells+ (- (* 80 25) (string-size +terminal-prompt+) 1))

(defun terminal-expression-eval(line)
  "Разбор вычисления, его вычисление"
  (handle
   (let ((res (funcall (lisp-s-expr)
                       (stream-from-list (lisp-lexer line)))))
     (cond ((null res)
            (print "invalid expression"))
           ((get-byte (cdr res))
            (print "more than one expression"))
           (t
            (print (eval (token-value (car res)))))))
   (parse-error (message)
                (print "parse invalid, error message:" message))
   (error (message)
          (print "error:" message))))

(defun terminal-key-input (scan)
  "Регистрирование нажатия кнопок клавиатуры"
  (let ((c (if (or (key-pressed +key-left-shift+) (key-pressed +key-right-shift+))
               (scan-to-shift-char scan)
               (scan-to-char scan))))
    (when c
      (putchar c)
      (if (= scan +key-enter+)
          (progn
            (terminal-expression-eval (implode (reverse *terminal-buffer*)))
            (setq *terminal-buffer* nil)
            (putstring "> "))
          (setq *terminal-buffer* (cons c *terminal-buffer*))))))

(defun terminal-cursor-position ()
  "Номер ячейки курсора"
  (labels ((cursor-byte (reg)
             (outb +crtc-index+ reg)
             (& (inb +crtc-data+) 0xff)))
    (+ (<< (cursor-byte +cursor-high+) 8)
       (cursor-byte +cursor-low+))))

(defun terminal-redraw-input ()
  "Восстановление ввода после очистки экрана"
  (let ((rest *terminal-buffer*) (chars nil) (n 0))
    (while (and rest (< n +terminal-redraw-cells+))
      (setq chars (cons (car rest) chars)
            rest (cdr rest))
      (incf n))
    (set-cursor 0 0)
    (putstring +terminal-prompt+)
    (dolist (c chars) (putchar c))))

(defun terminal-prefix ()
  "Получение последнего вводимого ключевого слова"
  (let ((rest *terminal-buffer*) (chars nil))
    (while (and rest (or (is-alpha (car rest)) (is-digit (car rest))
                         (is-lisp-symbol (car rest))))
      (setq chars (cons (car rest) chars)
            rest (cdr rest)))
    (when (and chars (not (is-digit (car chars)))) (implode chars))))

(defun terminal-tab ()
  "Вывод подсказок по последнему ключевому слову"
  (let* ((pre (terminal-prefix))
         (words (and pre (trie-str *terminal-trie* pre))))
    (when words
      (putchar (code-char 10))
      (putstring (car words))
      (dolist (word (cdr words))
        (putstring ", ")
        (putstring word))
      (putchar (code-char 10))
      (putstring +terminal-prompt+)
      (dolist (c (reverse *terminal-buffer*)) (putchar c)))))

(defun terminal-key-down (scan)
  "Обработка клавиш терминала с учётом Backspace"
  (if (= scan +key-backspace+)
      (when *terminal-buffer*
        (setq *terminal-buffer* (cdr *terminal-buffer*))
        (let ((pos (terminal-cursor-position)))
          (when (> pos 0) (putchar (code-char 8)))
          (when (<= pos (+ (string-size +terminal-prompt+) 1))
            (terminal-redraw-input))))
      (if (= scan +key-tab+)
          (terminal-tab)
          (terminal-key-input scan))))

(defun terminal ()
  "Запуск терминала"
  (setq *terminal-buffer* nil)
  (setq *terminal-trie* (trie-from-symbols (symbol-table)))
  (setq *key-down-handler* #'terminal-key-down)
  (putstring "> "))

(terminal)
