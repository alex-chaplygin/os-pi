(defconst +TTF-SIGNATURE1+ #(0x00 0x01 0x00 0x00))
(defconst +TTF-SIGNATURE2+ #(0x74 0x72 0x75 0x65))

(defun make-ttf-sig (str)
  "Преобразование теги ttf в массив байт"
  (list-to-array (map #'char-code (explode str))))

(defconst +CMAP+ (make-ttf-sig "cmap")) ; Таблица отображения символов на глифы (кодировка)
(defconst +HEAD+ (make-ttf-sig "head")) ; Заголовок шрифта
(defconst +HHEA+ (make-ttf-sig "hhea")) ; Заголовок горизонтального выравнивания (метрик)
(defconst +MAXP+ (make-ttf-sig "maxp")) ; Таблица максимальных параметров (профиль ограничений)
(defconst +NAME+ (make-ttf-sig "name")) ; Таблица имен и метаданных (название, копирайт и др.)
(defconst +OS2+ (make-ttf-sig "os2 ")) ; Специфичные метрики для OS/2 и Windows
(defconst +POST+ (make-ttf-sig "post")) ; Информация для PostScript-принтеров и интерпретаторов
(defconst +GLYF+ (make-ttf-sig "glyf")) 

; Константы таблицы cmap
(defconst +CMAP-FORMAT4+ 4)
(defconst +CMAP-FORMAT12+ 12)
(defconst +CMAP-PLATFORM-UNICODE+ 0)
(defconst +CMAP-PLATFORM-MICROSOFT+ 3)
(defconst +CMAP-ENCODING-MICROSOFT-UNICODE-BMP+ 1)
(defconst +CMAP-ENCODING-MICROSOFT-UNICODE-UCS4+ 10)
(defconst +TTF-TAG-LENGTH+ 4)

; Константы таблицы glyf
(defconst +GLYF-INT16-SIGN+ 0x8000) ; Граница отрицательных значений int16
(defconst +GLYF-INT16-RANGE+ 0x10000) ; Модуль представления int16
(defconst +GLYF-BOUNDS-SIZE+ 8) ; Размер полей ограничивающего прямоугольника
; Флаги простого глифа
(defconst +GLYF-ON-CURVE+ 0x01) ; Точка лежит на кривой, иначе является управляющей
(defconst +GLYF-X-SHORT+ 0x02) ; Приращение координаты X занимает 1 байт
(defconst +GLYF-Y-SHORT+ 0x04) ; Приращение координаты Y занимает 1 байт
(defconst +GLYF-REPEAT+ 0x08) ; Следующий байт содержит количество дополнительных повторений флага
(defconst +GLYF-X-SAME+ 0x10) ; Приращение X положительное или равно нулю в зависимости от X-SHORT
(defconst +GLYF-Y-SAME+ 0x20) ; Приращение Y положительное или равно нулю в зависимости от Y-SHORT

; Флаги составного глифа
(defconst +GLYF-ARG-WORDS+ 0x0001) ; Аргументы компонента занимают по 2 байта, иначе по 1 байту
(defconst +GLYF-ARGS-XY+ 0x0002) ; Аргументы являются смещениями по X и Y, иначе индексами точек
(defconst +GLYF-SCALE+ 0x0008) ; Единый коэффициент масштабирования по обеим осям
(defconst +GLYF-MORE+ 0x0020) ; После текущего компонента следует ещё один компонент
(defconst +GLYF-XY-SCALE+ 0x0040) ; Отдельные коэффициенты масштабирования по осям X и Y
(defconst +GLYF-MATRIX+ 0x0080) ; Преобразование компонента задаётся матрицей 2 на 2
(defconst +GLYF-INSTRUCTIONS+ 0x0100) ; После последнего компонента записаны инструкции хинтинга
(defconst +GLYF-SCALED-OFFSET+ 0x0800) ; К смещению компонента применяется матрица преобразования


(defun ttf-signature ()
  "Ожидает сигнатуру ttf"
  (parse-or (parse-elem-array +TTF-SIGNATURE1+) (parse-elem-array +TTF-SIGNATURE2+)))


(defun ttf-table-tag ()
  "Тег - тип таблицы, 4 символа, преобразуем в строку"
  (parse-app (parse-array 4) #'(lambda (a) (arr-get-str a 0 4))))

(defun cmap-not-format ()
  "разбор таблици cmap формата отсутсвует"
  (parse-suc 'not-format))

(defun cmap-format12-group ()
  "Группа отображения символов в глифы для cmap формата 12"
  (&&& start-char-code-> #'get-dword
       end-char-code-> #'get-dword
       start-glyph-id-> #'get-dword
       return (list start-char-code end-char-code start-glyph-id)))

(defun cmap-format12 ()
  "Разбор подтаблицы cmap формата 12 (Unicode UCS-4)"
  (&&& (parse-elem-word +CMAP-FORMAT12+)
       reserved-> #'get-word
       length-> #'get-dword
       language-> #'get-dword
       num-groups-> #'get-dword
       groups-> (parse-many-n num-groups (cmap-format12-group))
       return (list +CMAP-FORMAT12+ reserved length language num-groups groups)))

(defun cmap-format4 ()
  "Разбор подтаблицы cmap формата 4 (Unicode BMP)"
  (&&&
   (parse-elem-word +CMAP-FORMAT4+)
   length-> #'get-word
   language-> #'get-word
   seg-count-x2-> #'get-word
   search-range-> #'get-word
   entry-selector-> #'get-word
   range-shift-> #'get-word
   end-code-> (parse-many-n (/ seg-count-x2 2) #'get-word)
   (parse-elem-word 0)
   start-code-> (parse-many-n (/ seg-count-x2 2) #'get-word)
   id-delta-> (parse-many-n (/ seg-count-x2 2) #'get-word)
   id-range-offset-> (parse-many-n (/ seg-count-x2 2) #'get-word)
   return (list +CMAP-FORMAT4+
                length
                language
                seg-count-x2
                search-range
                entry-selector
                range-shift
                end-code
                start-code
                id-delta
                id-range-offset)))

(defun ttf-cmap-record ()
  "Запись кодировки таблицы cmap"
  (&&&
   platform-id-> #'get-word
   encoding-id-> #'get-word
   offset-> #'get-dword
   subtable-> (parse-or
               (cmap-format4)
               (cmap-format12)
               (cmap-not-format))
   return (list 'platform-id platform-id encoding-id offset subtable)))

(defun ttf-cmap ()
  "Разбор таблицы отображения символов на глифы (кодировка)"
  (&&& version-> #'get-word
       num-tables-> #'get-word
       records-> (parse-many-n num-tables (ttf-cmap-record))
       return (list version num-tables records)))

(defun glyf-flag-set-p (flag mask)
  "Проверка наличия установленного бита во флаге"
  (!= (& flag mask) 0))

(defun glyf-int16 (value)
  "Преобразование беззнакового 16-битного числа в знаковое"
  (if (>= value +GLYF-INT16-SIGN+)
      (- value +GLYF-INT16-RANGE+)
      value))

(defun glyf-skip (size)
  "Парсер пропускает заданное количество байт"
  #'(lambda (s)
      (if (< (+ (astream-byte-num s) size)
             (array-size (astream-arr s)))
          (cons nil (stream-seek s size 'seek-cur))
          nil)))

(defun glyf-axis-format (flag short-mask same-mask)
  "Определение формата хранения приращения координаты"
  (cond
    ((glyf-flag-set-p flag short-mask)
     (if (glyf-flag-set-p flag same-mask)
         'positive-byte
         'negative-byte))
    ((glyf-flag-set-p flag same-mask) 'zero)
    (t 'signed-word)))

(defun glyf-analyze-flag (flag)
  "Анализ флага точки простого глифа"
  (list
    (if (glyf-flag-set-p flag +GLYF-ON-CURVE+)
        'on-curve
        'control)
    (glyf-axis-format flag +GLYF-X-SHORT+ +GLYF-X-SAME+)
    (glyf-axis-format flag +GLYF-Y-SHORT+ +GLYF-Y-SAME+)
    (glyf-flag-set-p flag +GLYF-REPEAT+)))

(defun glyf-flags (num-points)
  "Разбор флагов всех точек с учётом повторений"
  (cond
    ((= num-points 0) (parse-suc nil))
    ((< num-points 0) (parse-fail))
    (t
     (&&& flag-> #'get-byte
          info-> (parse-suc (glyf-analyze-flag flag))
          additional-> (if (forth info)
                           #'get-byte
                           (parse-suc 0))
          rest-flags-> (glyf-flags
                         (- num-points (+ additional 1)))
          return (append
                   (make-list (+ additional 1) info)
                   rest-flags)))))

(defun glyf-delta (format)
  "Разбор приращения координаты в зависимости от формата"
  (case format
    ('zero (parse-suc 0))
    ('positive-byte #'get-byte)
    ('negative-byte
     (parse-app #'get-byte #'(lambda (x) (- 0 x))))
    ('signed-word
     (parse-app #'get-word #'glyf-int16))
    (otherwise (parse-fail))))

(defun glyf-coordinates (flags get-format previous)
  "Разбор последовательности координат с учётом приращений"
  (if (null flags)
      (parse-suc nil)
      (&&& delta-> (glyf-delta
                     (funcall get-format (car flags)))
           coordinates-> (glyf-coordinates
                           (cdr flags) get-format
                           (+ previous delta))
           return (cons (+ previous delta) coordinates))))

(defun glyf-points (xs ys flags)
  "Формирование списка троек: координата X, Y и тип точки"
  (if (null flags)
      nil
      (cons (list (car xs)
                  (car ys)
                  (caar flags))
            (glyf-points (cdr xs)
                         (cdr ys)
                         (cdr flags)))))

(defun ttf-glyf-simple (number-of-contours)
  "Разбор простого глифа"
      (&&& end-points-> (parse-many-n
                          number-of-contours #'get-word)
           instruction-length-> #'get-word
           (glyf-skip instruction-length)
           flags-> (glyf-flags (+ (last end-points) 1))
           xs-> (glyf-coordinates flags #'second 0)
           ys-> (glyf-coordinates flags #'third 0)
           return (glyf-points xs ys flags)))

(defun ttf-glyf-header ()
  "Разбор заголовка глифа"
  (&&& number-of-contours-> (parse-app #'get-word #'glyf-int16)
       (glyf-skip +GLYF-BOUNDS-SIZE+)
       return number-of-contours))

(defun ttf-glyf ()
  "Разбор глифа таблицы glyf"
  (&&& number-of-contours-> (ttf-glyf-header)
       points-> (if (>= number-of-contours 0)
                    (ttf-glyf-simple number-of-contours)
                    (parse-suc nil))
       return points))

(defun ttf-table (sig parser)
  "Разбор таблицы с сигнатурой sig. Выполняет перемотку потока на нужную позицию, и вызывает разбор таблицы parser"
  (&&& (parse-elem-array sig)
       checksum-> #'get-dword
       offset-> #'get-dword
       length-> #'get-dword
       table-> #'(lambda (s)
		   (let* ((res (funcall parser (stream-seek s offset 'seek-set))))
		     (if res (cons (car res) s) (error "Cannot parse table" (arr-get-str a 0 4)))))
       return table))

(defun ttf-table-rec ()
  "Запись таблицы"
  (&&& (ttf-table-tag) #'get-dword #'get-dword #'get-dword))

(defun ttf ()
  "Файл TTF"
  (&&& (ttf-signature)
       num-tables-> #'get-word
       #'get-word #'get-word #'get-word
       tables-> (parse-many-n num-tables (parse-or (ttf-table +CMAP+ (ttf-cmap))
						   (ttf-table +GLYF+ (ttf-glyf)) (ttf-table-rec)))
       return tables))


(defun load-font (font-data)
  "Загрузить шрифт из массива байт font-data"
  (let ((f (funcall (ttf) (stream-from-arr font-data t))))
    (if f (car f) "Ошибка загрузки шрифта")))