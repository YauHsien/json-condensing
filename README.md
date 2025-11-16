# 關於一則據說是 Stripe 的面試問題

寫一個函式來扁平化一個巢狀字典。用句點將鍵命名空間化。

舉例來說，給定以下字典：

```json
{
"key": 3,
"foo": {
"a": 5,
"bar": {
"baz": 8
}
}
}
```

它應該變成：

```json
{
"key": 3,
"foo.a": 5,
"foo.bar.baz": 8
}
```

你可以假設鍵中不包含句點，也就是說，不會發生衝突。

## 我的 Lisp 解 (在 2025/11/15 ~ 16 撰寫程式)

```lisp
(setq input "
{
 \"key\": 3,
 \"foo\": {
           \"a\": 5,
           \"bar\": {
                     \"baz\": 8
                    }
          }
}
             ")

(defun get-state-ladder () (list :state))

(defun put-state (state-ladder) "(field, expect-value, collect-term)"
  (setf (cdr (last state-ladder)) (list (list "" nil nil))))

(defun drop-state (state-ladder)
  (setf (cdr state-ladder) (cdr (butlast state-ladder))))

(defun append-field (character state-ladder)
  (setf (caar (last state-ladder))
        (concatenate 'string (caar (last state-ladder)) (string character))))

(defun clear-field (state-ladder)
  (setf (caar (last state-ladder)) ""))

(defun expect-value (state-ladder)
  (setf (cadar (last state-ladder)) t)
  (no-collect-term state-ladder))

(defun no-expect-value (state-ladder)
  (setf (cadar (last state-ladder)) nil)
  (no-collect-term state-ladder))

(defun expect-value-p (state-ladder)
  (cadar (last state-ladder)))

(defun collect-term (state-ladder)
  (setf (caddar (last state-ladder)) t))

(defun no-collect-term (state-ladder)
  (setf (caddar (last state-ladder)) nil))

(defun collect-term-p (state-ladder)
  (caddar (last state-ladder)))

(defun collect-key (state-ladder)
  (let ((keys (mapcar #'car (cdr state-ladder))))
    (format nil "\"~{~a~^.~}\":" keys)))


(defun collect-key-p (state-ladder)
  (and (not (expect-value-p state-ladder)) (collect-term-p state-ladder)))

(defun collect-value-p (state-ladder)
  (and (expect-value-p state-ladder) (collect-term-p state-ladder)))


(defun process-character (character state-ladder)
  (let ((not-init-p (equal (list :state) state-ladder)))
    (case character
      (#\: (or not-init-p (expect-value state-ladder)) nil)
      (#\{ (or not-init-p (progn
                            (no-expect-value state-ladder) (no-collect-term state-ladder)))
           (put-state state-ladder)
           (if not-init-p (list (string #\{))))
      (#\} (or not-init-p (drop-state state-ladder))
           (if (equal (list :state) state-ladder) (list (string #\}))))
      (#\" (cond (not-init-p nil)
                 ((collect-key-p state-ladder) (no-collect-term state-ladder) nil)
                 ((not (expect-value-p state-ladder)) (collect-term state-ladder) nil)
                 ((collect-value-p state-ladder) (no-expect-value state-ladder) nil)
                 ((expect-value-p state-ladder) (collect-term state-ladder) (collect-key state-ladder))))
      (#\, (if (or not-init-p (collect-value-p state-ladder))
               (progn (no-expect-value state-ladder)
                      (clear-field state-ladder)
                      (list (string #\,) (string #\newline)))))
      (otherwise (cond (not-init-p nil)
                       ((collect-key-p state-ladder) (append-field character state-ladder) nil)
                       ((collect-value-p state-ladder) (list (string character)))
                       ((and (expect-value-p state-ladder) (not (eq character #\ ))
                             (not (eq character #\")))
                        (collect-term state-ladder)
                        (list (collect-key state-ladder) (string character))))))))

(defun process (input)
  (let ((state (get-state-ladder)))
    (loop for c across input collect (process-character c state))))

(defun solve (input)
  (format nil "~{~a~}" (apply #'append (process input))))
```

## 解答圖示
<img width="736" height="330" alt="image" src="https://github.com/user-attachments/assets/198f0f4e-8d95-453c-867d-8cd41e274953" />
