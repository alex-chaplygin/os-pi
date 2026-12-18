(unit-tests 'trie)

(defun test-trie-str (tree pre res)
  (print (assert (trie-str tree pre) res)))

(deftest t-make-trie ()
  "Пустое дерево со 128 ячейками для символов ASCII"
  (print (assert (array-size (cdr (make-trie))) 128)))

(deftest t-trie-add ()
  "Добавление слова"
  (let ((empty (make-trie))
        (old nil)
        (tree nil))
    (setq old (trie-add empty "LET*"))
    (setq tree (trie-add old "LIST"))
    (setq tree (trie-add tree "LET"))
    (test-trie-str empty "" nil)
    (test-trie-str old "L" '("LET*"))
    (test-trie-str tree "LE" '("LET" "LET*"))))

(deftest t-trie-str ()
  "Поиск по общему префиксу, целому слову и отсутствующему префиксу"
  (let ((tree (make-trie)))
    (setq tree (trie-add tree "LIST"))
    (setq tree (trie-add tree "LET"))
    (setq tree (trie-add tree "LET*"))
    (test-trie-str tree "L" '("LET" "LET*" "LIST"))
    (test-trie-str tree "LET" '("LET" "LET*"))
    (test-trie-str tree "LIST" '("LIST"))
    (test-trie-str tree "LETTER" nil)))

(deftest t-trie-order ()
  "Поиск без учёта регистра и вывод строк в порядке ASCII"
  (let ((tree (make-trie)))
    (setq tree (trie-add tree "A"))
    (setq tree (trie-add tree "A1"))
    (setq tree (trie-add tree "A*"))
    (setq tree (trie-add tree "A1"))
    (setq tree (trie-add tree ""))
    (test-trie-str tree "a" '("A" "A*" "A1"))
    (test-trie-str tree "" '("" "A" "A*" "A1"))))

(deftest t-trie-long ()
  "Поиск строки из 64 символов по пустому префиксу"
  (let ((word (make-string 64 #\A))
        (tree (make-trie)))
    (setq tree (trie-add tree word))
    (test-trie-str tree "" (list word))))

(run-tests)
