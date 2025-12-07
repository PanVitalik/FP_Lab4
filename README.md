<p align="center"><b>МОНУ НТУУ КПІ ім. Ігоря Сікорського ФПМ СПіСКС</b></p>
<p align="center">
<b>Звіт з лабораторної роботи 4</b><br/>
"Функції вищого порядку та замикання"<br/>
дисципліни "Вступ до функціонального програмування"
</p>
<p align="right"><b>Студент</b>: Лисенко Віталій КВ-22</p>
<p align="right"><b>Рік</b>: 2025</p>

## Загальне завдання
Завдання складається з двох частин:
1. Переписати функціональну реалізацію алгоритму сортування з лабораторної
роботи 3 з такими змінами:
- використати функції вищого порядку для роботи з послідовностями (де/якщо
це доречно, в разі, якщо функції вищого порядку не були використані при
реалізації л.р. №3);
- додати до інтерфейсу функції (та використання в реалізації) два ключових
параметра: key та test , що працюють аналогічно до того, як працюють
параметри з такими назвами в функціях, що працюють з послідовностями (р.
12). При цьому key має виконатись мінімальну кількість разів.
2. Реалізувати функцію, що створює замикання, яке працює згідно із завданням за
варіантом (див. п 4.1.2). Використання псевдофункцій не забороняється, але, за
можливості, має бути зменшене до необхідного мінімуму.

## Варіант першої частини 3
Алгоритм сортування обміном No2 (із використанням прапорця) за незменшенням.

## Лістинг реалізації першої частини завдання
```lisp
;; Основна функція для сортування бульбашкою у функціональному стилі
(defun bubble-sort-functional (data &key (key #'identity) (test #'>))
  ;; Створюємо список пар (значення-ключа . оригінал),
  (let* ((decorated-data (mapcar (lambda (x) (cons (funcall key x) x)) data))
         (size (length decorated-data)))
    
    ;; Виконуємо сортування над декорованим списком
    (let ((sorted-decorated (outer-recursion decorated-data (1- size) test)))
      
      ;; Витягуємо оригінальні елементи (CDR пари),
      (mapcar #'cdr sorted-decorated))))
      
;; Зовнішній рекурсивний цикл (контролює кількість проходів)
(defun outer-recursion (data boundary test)
  (multiple-value-bind (updated-data swap-occurred)
      (single-pass data boundary test)
    (if (or (zerop swap-occurred) (<= boundary 0))
        updated-data
        (outer-recursion updated-data (1- boundary) test))))
        
;; Один прохід по списку з порівняннями та обмінами
(defun single-pass (data boundary test)
  (if (or (<= boundary 0) (null (cdr data)))
      (values data 0) 
      
      (let* ((fst (car data))       
             (snd (cadr data))     
             (fst-key (car fst))  
             (snd-key (car snd)))  
        
        (if (funcall test fst-key snd-key)
            (multiple-value-bind (processed-tail swap-flag)
                (single-pass (cons fst (cddr data)) (1- boundary) test)
              (values (cons snd processed-tail) 1))
            
            (multiple-value-bind (processed-tail swap-flag)
                (single-pass (cdr data) (1- boundary) test)
              (values (cons fst processed-tail) swap-flag))))))
```

### Тестові набори та утиліти першої частини завдання
```lisp
;; Тестування
(defun check-functional-sort (name input expected &rest args)
  (format t "~:[FAILED~; passed~]... ~a~%"
          (equal (apply #'bubble-sort-functional input args) expected) 
          name))

(defun test-functional-sort ()
  (format t "=== Базові тести ===~%")
  (check-functional-sort "Пустий список"
                         nil nil)
  (check-functional-sort "Одиночний елемент"
                         '(5) '(5))
  (check-functional-sort "Впорядкована послідовність"
                         '(1 2 3 4 5) '(1 2 3 4 5))
  (check-functional-sort "Обернена послідовність"
                         '(5 4 3 2 1) '(1 2 3 4 5))
  (check-functional-sort "Довільний набір" 
                         '(6 1 5 3 2 4 0) '(0 1 2 3 4 5 6))
  (check-functional-sort "Повторювані значення"
                         '(4 2 1 3 2 4) '(1 2 2 3 4 4))

  (format t "~%=== Тести з параметром :TEST ===~%")
  (check-functional-sort "Сортування за спаданням (test #'<)"
                         '(1 5 2 4 3) 
                         '(5 4 3 2 1)
                         :test #'<)
  
  (check-functional-sort "Сортування рядків (test #'string>)"
                         '("banana" "apple" "cherry") 
                         '("apple" "banana" "cherry")
                         :test #'string>) 

  (format t "~%=== Тести з параметром :KEY ===~%")
  (check-functional-sort "Ключ: довжина списку (key #'length)"
                         '((1 2 3) (1) (1 2) (1 2 3 4)) 
                         '((1) (1 2) (1 2 3) (1 2 3 4))
                         :key #'length)

  (check-functional-sort "Ключ: остання цифра (lambda)"
                         '(15 21 4 33 10) 
                         '(10 21 33 4 15)
                         :key (lambda (x) (rem x 10)))
                         
  (check-functional-sort "Ключ: перший елемент пари (car)"
                         '((3 . c) (1 . a) (2 . b))
                         '((1 . a) (2 . b) (3 . c))
                         :key #'car)) 

(test-functional-sort)
```

### Тестування першої частини завдання
```lisp
=== Базові тести ===
 passed... Пустий список
 passed... Одиночний елемент
 passed... Впорядкована послідовність
 passed... Обернена послідовність
 passed... Довільний набір
 passed... Повторювані значення

=== Тести з параметром :TEST ===
 passed... Сортування за спаданням (test #'<)
 passed... Сортування рядків (test #'string>)

=== Тести з параметром :KEY ===
 passed... Ключ: довжина списку (key #'length)
 passed... Ключ: остання цифра (lambda)
 passed... Ключ: перший елемент пари (car)
```

## Варіант другої частини 1
Написати функцію add-prev-fn , яка має один ключовий параметр — функцію
transform . add-prev-fn має повернути функцію, яка при застосуванні в якості
першого аргументу mapcar разом з одним списком-аргументом робить наступне: кожен
елемент списку перетворюється на точкову пару, де в комірці CAR знаходиться значення
поточного елемента, а в комірці CDR знаходиться значення попереднього елемента
списку. Якщо функція transform передана, тоді значення поточного і попереднього
елементів, що потраплять у результат, мають бути змінені згідно transform .
transform має виконатись мінімальну кількість разів.
```lisp 
CL-USER> (mapcar (add-prev-fn) '(1 2 3))
((1 . NIL) (2 . 1) (3 . 2))
CL-USER> (mapcar (add-prev-fn :transform #'1+) '(1 2 3))
((2 . NIL) (3 . 2) (4 . 3))
```

## Лістинг реалізації другої частини завдання
```lisp
;; Створює замикання, що повертає пару (поточний . попередній).
(defun add-prev-fn (&key (transform #'identity))
  (let ((prev nil))
    (lambda (x)
      (let ((curr-val (funcall transform x)))
        (prog1 (cons curr-val prev)
          (setq prev curr-val))))))
```

### Тестові набори та утиліти другої частини завдання
```lisp
;;; Тестування
(defun check-add-prev (name input expected &rest args)
  (let ((closure (apply #'add-prev-fn args)))
    (format t "~:[FAILED~; passed~]... ~a~%"
            (equal (mapcar closure input) expected)
            name)))

(defun test-add-prev ()
  (format t "~%~%=== Тестування add-prev-fn ===~%")

  (check-add-prev "Базовий випадок (числа)"
                  '(1 2 3)
                  '((1) (2 . 1) (3 . 2)))

  (check-add-prev "З трансформацією (1+)"
                  '(1 2 3)
                  '((2) (3 . 2) (4 . 3))
                  :transform #'1+)

  (check-add-prev "З трансформацією (квадрат)"
                  '(2 4 5)
                  '((4) (16 . 4) (25 . 16))
                  :transform (lambda (x) (* x x)))

  (check-add-prev "Символи"
                  '(a b c)
                  '((a) (b . a) (c . b)))

  (check-add-prev "Пустий список"
                  nil
                  nil)

  (check-add-prev "Один елемент"
                  '(99)
                  '((99))))

(test-add-prev)
```

### Тестування другої частини завдання
```lisp
=== Тестування add-prev-fn ===
 passed... Базовий випадок (числа)
 passed... З трансформацією (1+)
 passed... З трансформацією (квадрат)
 passed... Символи
 passed... Пустий список
 passed... Один елемент
```