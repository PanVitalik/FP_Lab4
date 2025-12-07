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


;; Створює замикання, що повертає пару (поточний . попередній).
(defun add-prev-fn (&key (transform #'identity))
  (let ((prev nil))
    (lambda (x)
      (let ((curr-val (funcall transform x)))
        (prog1 (cons curr-val prev)
          (setq prev curr-val))))))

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