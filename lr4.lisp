;; -*- coding: utf-8 -*-

;;; ================================================================
;;; ЧАСТИНА 1: Функціональне сортування вставкою (Insertion Sort)

(defun insert-entry (item item-key sorted-lst key-fn test-fn)
  "Допоміжна функція: вставляє item у sorted-lst, використовуючи item-key для порівняння."
  (cond
    ((null sorted-lst)
     (list item))
    
    ;; Порівняння: використовуємо test-fn
    ((funcall test-fn item-key (funcall key-fn (car sorted-lst)))
     (cons item sorted-lst))
    
    ;; Рекурсивний крок: шукаємо місце далі
    (t
     (cons (car sorted-lst)
           (insert-entry item item-key (cdr sorted-lst) key-fn test-fn)))))

(defun functional-insertion-sort (lst &key (key #'identity) (test #'<))
  "Сортування вставкою. Приймає ключові параметри :key та :test."
  (if (null lst)
      nil
      ;; Рекурсивно сортуємо хвіст списку
      (let ((sorted-tail (functional-insertion-sort (cdr lst) :key key :test test))
            ;; Обчислюємо ключ для елемента, що вставляється
            (item-key (funcall key (car lst))))
        
        ;; Викликаємо вставку з уже обчисленим ключем
        (insert-entry (car lst) item-key sorted-tail key test))))

;;; ================================================================
;;; ЧАСТИНА 2: Замикання для reduce
;;; ================================================================

(defun add-next-reducer (&key (transform #'identity))
  "Створює замикання для reduce, яке формує пари (поточний . наступний)."
  ;; Повертаємо анонімну функцію, яка захоплює значення transform
  (lambda (curr acc)
    (let* ((next-val (if (null acc) nil (caar acc)))
           
           ;; Застосовуємо трансформацію до поточного елемента
           (curr-val (funcall transform curr)))
      
      ;; Формуємо пару (curr . next) і додаємо до списку результатів
      (cons (cons curr-val next-val) acc))))

;;; ТЕСТУВАННЯ

(defun check-result (name condition)
  (format t "~:[FAILED~;passed~] ... ~a~%" condition name))

(defun test-lab-4 ()
  (format t "~%--- PART 1 TESTS: INSERTION SORT (HOF) ---~%")
  
  ;; 1. Стандартний тест (числа, за замовчуванням <)
  (check-result "Numbers default (<)"
                (equal (functional-insertion-sort '(3 1 4 1 5 9 2)) 
                       '(1 1 2 3 4 5 9)))

  ;; 2. Зворотне сортування (передаємо test #'>)
  (check-result "Numbers reverse (>)"
                (equal (functional-insertion-sort '(1 2 3 4 5) :test #'>) 
                       '(5 4 3 2 1)))

  ;; 3. Сортування за довжиною підсписків (key #'length)
  ;; ((1 2 3) (1) (1 2)) -> ((1) (1 2) (1 2 3))
  (check-result "Lists by length (key #'length)"
                (equal (functional-insertion-sort '((1 2 3) (1) (1 2)) :key #'length)
                       '((1) (1 2) (1 2 3))))

  ;; 4. Сортування пар (Symbol . Number) за числом спаданням
  (check-result "Pairs by CDR desc (key #'cdr, test #'>)"
                (equal (functional-insertion-sort '((a . 10) (b . 5) (c . 20)) :key #'cdr :test #'>)
                       '((c . 20) (a . 10) (b . 5))))


  (format t "~%--- PART 2 TESTS: CLOSURE REDUCER ---~%")
  
  ;; 1. Стандартний випадок без трансформації
  (check-result "Simple list (1 2 3)"
                (equal (reduce (add-next-reducer) 
                               '(1 2 3) 
                               :from-end t 
                               :initial-value nil)
                       '((1 . 2) (2 . 3) (3 . NIL))))

  ;; 2. З використанням трансформації (1+)
  ;; 1->2 (next 3), 2->3 (next 4), 3->4 (next nil)
  (check-result "Transform 1+ list (1 2 3)"
                (equal (reduce (add-next-reducer :transform #'1+) 
                               '(1 2 3) 
                               :from-end t 
                               :initial-value nil)
                       '((2 . 3) (3 . 4) (4 . NIL))))

  ;; 3. Тест на порожній список
  (check-result "Empty list"
                (equal (reduce (add-next-reducer) 
                               '() 
                               :from-end t 
                               :initial-value nil)
                       '())))
