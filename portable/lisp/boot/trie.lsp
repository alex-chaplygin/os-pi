(defun trie-make-node (end)
  "Создать узел"
  (cons end (make-array 128)))

(defun make-trie ()
  "Создать пустое префиксное дерево"
  (trie-make-node nil))

(defun trie-add-str (trie str)
  "Добавить строку или список символов в дерево"
  (when (stringp str) (setq str (explode str)))
  (if (null str)
      (let ((node (trie-make-node t)))
        (when trie (copy-array (cdr trie) (cdr node)))
        node)
      (let ((p (and trie (car trie)))
            (a (make-array 128))
            (i (char-code (toupper (car str)))))
        (when trie (copy-array (cdr trie) a))
        (seta a i (trie-add-str (aref a i) (cdr str)))
        (cons p a))))

(defun trie-add (trie str)
  "Вернуть новое дерево с добавленной строкой str"
  (trie-add-str trie str))

(defun trie-from-symbols (symbols)
  "Построить префиксное дерево из таблицы символов"
  (let ((tree (make-trie)))
    (dolist (entry symbols)
      (setq tree (trie-add tree (symbol-name (car entry)))))
    tree))

(defun trie-str (trie pre)
  "Найти все строки с префиксом pre"
  (let ((prefix (str-toupper pre))
        (words nil))
    (labels ((find-node (node str)
               (if (or (null node) (null str))
                   node
                   (find-node (aref (cdr node) (char-code (car str))) (cdr str))))
             (codes (a i)
               (if (= i 128) nil
                   (let ((rest (codes a (++ i))))
                     (if (aref a i) (cons i rest) rest))))
             (walk (node word)
               (when (car node)
                 (setq words (cons word words)))
               (app #'(lambda (code)
                        (walk (aref (cdr node) code)
                              (concat word (make-string 1 (code-char code)))))
                    (codes (cdr node) 0))))
      (let ((node (find-node trie (explode prefix))))
        (when node (walk node prefix))))
    (reverse words)))
