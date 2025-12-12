<p align="center"><b>МОНУ НТУУ КПІ ім. Ігоря Сікорського ФПМ СПіСКС</b></p>
<p align="center">
<b>Звіт з лабораторної роботи 4</b><br>
"Функції вищого порядку та замикання"<br/>
дисципліни "Вступ до функціонального програмування"
</p>
<p align="right"><b>Студент</b>: Кривко Олександр Вікторович КВ-13<p>
<p align="right"><b>Рік</b>: 2024<p>

## Загальне завдання

Завдання складається з двох частин:

1. Переписати функціональну реалізацію алгоритму сортування з лабораторної
   роботи 3 з такими змінами:
   1. використати функції вищого порядку для роботи з послідовностями (де це доречно);
   2. додати до інтерфейсу функції (та використання в реалізації) два ключових
      параметра: key та test , що працюють аналогічно до того, як працюють
      параметри з такими назвами в функціях, що працюють з послідовностями. При
      цьому key має виконатись мінімальну кількість разів.
2. Реалізувати функцію, що створює замикання, яке працює згідно із завданням за
   варіантом (див. п 4.1.2). Використання псевдо-функцій не забороняється, але, за
   можливості, має бути мінімізоване.

## Варіант першої частини - 4

Алгоритм сортування вибором за незменшенням.

## Лістинг реалізації першої частини завдання

```lisp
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
```

### Тестові набори та утиліти першої частини

```lisp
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

  ;; 4. Cортування пар (Symbol . Number) за числом спаданням
  (check-result "Pairs by CDR desc (key #'cdr, test #'>)"
                (equal (functional-insertion-sort '((a . 10) (b . 5) (c . 20)) :key #'cdr :test #'>)
                       '((c . 20) (a . 10) (b . 5))))
```

### Тестування першої частини

```lisp
--- PART 1 TESTS: INSERTION SORT (HOF) ---
passed ... Numbers default (<)
passed ... Numbers reverse (>)
passed ... Lists by length (key #'length)
passed ... Pairs by CDR desc (key #'cdr, test #'>)
```

## Варіант другої частини - 4 

Написати функцію add-next-reducer , яка має один ключовий параметр — функцію
transform . add-next-reducer має повернути функцію, яка при застосуванні в якості
першого аргументу reduce робить наступне: кожен елемент списку-аргументу reduce
перетворюється на точкову пару, де в комірці CAR знаходиться значення поточного
елемента, а в комірці CDR знаходиться значення наступного елемента списку (тобто
того, що знаходиться "справа"). Якщо функція transform передана, тоді значення
поточного і наступного елементів, що потраплять у результат, мають бути змінені згідно
transform . Обмеження, які накладаються на використання функції-результату add-
next-reducer при передачі у reduce визначаються розробником (тобто, наприклад,
необхідно чітко визначити, якими мають бути значення ключових параметрів функції
reduce from-end та initial-value ). transform має виконатись мінімальну кількість
разів.

```lisp
CL-USER> (reduce (add-next-reducer)

'(1 2 3)
:from-end ...
:initial-value ...)

((1 . 2) (2 . 3) (3 . NIL))
CL-USER> (reduce (add-next-reducer :transform #'1+)

'(1 2 3)
:from-end ...
:initial-value ...)

((2 . 3) (3 . 4) (4 . NIL))
```

## Лістинг другої функції

```lisp
(defun add-next-reducer (&key (transform #'identity))
  "Створює замикання для reduce, яке формує пари (поточний . наступний)."
  ;; Повертаємо анонімну функцію, яка захоплює значення transform
  (lambda (curr acc)
    (let* ((next-val (if (null acc) nil (caar acc)))
           
           ;; Застосовуємо трансформацію до поточного елемента
           (curr-val (funcall transform curr)))
      
      ;; Формуємо пару (curr . next) і додаємо до списку результатів
      (cons (cons curr-val next-val) acc))))
```

### Тестові набори та утиліти

```lisp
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

```

### Тестування

```lisp
--- PART 2 TESTS: CLOSURE REDUCER ---
passed ... Simple list (1 2 3)
passed ... Transform 1+ list (1 2 3)
passed ... Empty list
NIL
```
