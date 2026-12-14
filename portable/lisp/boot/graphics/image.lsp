(defun make-image (matrix w h)
  "Создать изображение с матрицей пикселей. Первое измерение - строки, второе - столбцы."
    (list matrix w h))

(defun image-width (i)
  "Получить ширину изображения"
  (second i))

(defun image-height (i)
  "Получить высоту изображения"
  (third i))

(defun image-matrix (i)
  "Получить строку пикселей с индексом row изображения"
  (car i))
