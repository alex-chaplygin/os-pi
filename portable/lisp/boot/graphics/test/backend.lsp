;; Константы цветов
(defconst +color-black+   0x00000000)
(defconst +color-red+     0x00ff0000)
(defconst +color-green+   0x0000ff00)
(defconst +color-blue+    0x000000ff)
(defconst +color-yellow+  0x00ffff00)
(defconst +color-cyan+    0x0000ffff)
(defconst +color-magenta+ 0x00ff00ff)
(defconst +color-white+   0x00ffffff)
(defconst +color-orange+ 0x00ff8800)

(svga-init 0 2)
(init-screen 1024 768)
(defun draw-screen-test ()
  "Тестирование вывода экрана"
  (let ((ofs *graphics-buffer*))
    (for y 0 *screen-height*
	 (for x 0 *screen-width*
	      (mem-set-int ofs +color-red+)
	      (setq ofs (+ ofs 4)))
	 (svga-update 0 y *screen-width* 1)
	 )
;;  (screen-add-rect '(0 . 0) '(640 . 480))
  ;;(draw-screen))
    ))

(defun test-part-screen (x y w h c)
  "Тестирование вывода части экрана"
  ;;(clear-screen)
  ;; (for yy y (+ y h)
  ;;      (for xx x (+ x w)
  ;;           (set-pixel xx yy c)))
  (svga-rect-fill c x y w h)
  (screen-add-rect '(0 . 0) '(640 . 480))
  (draw-screen))

(defun rect-test ()
  "Тестирование рисования полого прямоугольника"
;;  (draw-rect 30 10 200 100 +color-red+)
  (svga-rect-fill +color-cyan+ 30 10 800 300)
  (screen-add-rect '(0 . 0) '(640 . 480))
  (draw-screen))

(defun rectf-test ()
  "Тестирование рисования заполненного прямоугольника"
  ;;(clear-screen)
  (draw-rectf 30 10 200 100 +color-green+)
  (draw-screen))

(defun line-test ()
  "Тестирование рисования прямой линии"
 ;; (clear-screen)
  (draw-line 100 100 150 100 +color-red+)
  (draw-line 100 100 50 100  +color-green+)
  (draw-line 100 100 100 170 +color-blue+)
  (draw-line 100 100 100 50  +color-yellow+)
  (draw-line 100 100 160 160 +color-cyan+)
  (draw-line 100 100 40 160  +color-magenta+)
  (draw-line 100 100 140 60  +color-white+)
  (draw-line 100 100 60 40   +color-orange+)
  (draw-screen))

(defun circle-test ()
  "Тестирование рисования круга"
  ;;(clear-screen)
  (draw-circle 100 100 20 +color-cyan+)
  (draw-screen))

(defun bezier-test ()
  "Тестирование рисования кривой Безье"
 ;; (clear-screen)
  (screen-add-rect '(30 . 0) '(319 . 120))
  (draw-bezier-curve '(50 . 50)  '(50 . 120)  '(100 . 0)   '(100 . 80)  20 +color-red+)
  (draw-bezier-curve '(20 . 120) '(30 . 100)  '(140 . 100) '(150 . 120) 20 +color-green+)
  (draw-bezier-curve '(160 . 100) '(170 . 10) '(300 . 100) '(319 . 100) 20 +color-blue+)
  (draw-bezier-curve '(30 . 30)  '(15 . 120)  '(100 . 20)  '(100 . 100) 20 +color-yellow+)
  (draw-screen))

(defun test-set-pixel ()
  "Тестирование установки пикселя"
 ;; (clear-screen)
  (screen-add-rect '(10 . 10) '(30 . 30))
  (set-pixel 10 10 +color-red+)
  (set-pixel 20 20 +color-green+)
  (set-pixel 30 30 +color-blue+)
  (draw-screen))

(defun test-fill-triangle ()
  "Тестирование заливки треугольника"
 ;; (clear-screen)
  (fill-triangle '(10 . 1) '(1 . 8) '(20 . 20) +color-magenta+)
  (draw-screen))

(defun test-draw-hline ()
  "Тестирование рисования горизонтальной линии"
;; (clear-screen)
  (draw-hline 50 100 80 +color-yellow+)
  (draw-screen))

 (defun test-draw-image ()
   "Тестирование вывода изображения"
   (let* ((width 10)
	  (height 10)
	  (m (alloc (* 16 16 4))))
    
     ;; (clear-screen)
     (for i 0 (<< 256 2) (seta m i i))
     (draw-image (make-image m 16 16) 200 100) 
     (screen-add-rect '(0 . 0) '(640 . 480))
     (draw-screen)))

;(draw-screen-test)
(clear-screen)
(test-part-screen 30 10 100 50 +color-red+)
(test-part-screen 70 30 120 70 +color-green+)
(test-part-screen 148 148 1 1 +color-blue+)

;;(rect-test)
;; (rectf-test)
(line-test)
;; (circle-test)
;;(draw-screen-test)
(bezier-test)
(test-draw-image)
;; (test-set-pixel)
;; (test-fill-triangle)
;; (test-draw-hline)
;; (test-draw-image)
;; (test-part-screen 70 30 120 70 +color-green+)

