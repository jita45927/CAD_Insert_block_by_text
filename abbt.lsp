(vl-load-com)

;; ============================================================
;; 剥离 MTEXT 格式控制码，返回纯文本内容
;; 处理 \P \A \C \f \F \H \W \s \S \Q \T 等格式码及 {} 嵌套
;; ============================================================
(defun strip-mtext-format (s / i n c r nxt)
  (setq i 1 n (strlen s) r "")
  (while (<= i n)
    (setq c (substr s i 1))
    (cond
      ((= c "\\")
       (setq i (1+ i))
       (if (<= i n)
         (progn
           (setq nxt (substr s i 1))
           (cond
             ((= nxt "P") (setq i (1+ i)))
             ((member nxt '("A" "C" "f" "F" "H" "W" "s" "S" "Q" "T"))
              (while (and (<= i n) (/= (substr s i 1) ";"))
                (setq i (1+ i))
              )
              (if (<= i n) (setq i (1+ i)))
             )
             ((= nxt "\\")
              (setq r (strcat r "\\"))
              (setq i (1+ i))
             )
             (T (setq i (1+ i)))
           )
         )
       )
      )
      ((= c "{") (setq i (1+ i)))
      ((= c "}") (setq i (1+ i)))
      (T (setq r (strcat r c)) (setq i (1+ i)))
    )
  )
  r
)

;; ============================================================
;; 规范化块名称：将非法字符替换为下划线
;; AutoCAD 块名禁止: < > / \ " : ; ? * | , =
;; 返回空字符串表示名称无效（如原内容为空）
;; ============================================================
(defun abbt-sanitize-name (name / i n c r)
  (if (or (null name) (= name ""))
    ""
    (progn
      (setq i 1 n (strlen name) r "")
      (while (<= i n)
        (setq c (substr name i 1))
        (if (member c '("<" ">" "/" "\\" "\"" ":" ";" "?" "*" "|" "," "="))
          (setq r (strcat r "_"))
          (setq r (strcat r c))
        )
        (setq i (1+ i))
      )
      r
    )
  )
)

;; ============================================================
;; 复制块定义：以 src-name 为模板创建 new-name 的新块
;; 流程: entmake BLOCK头 -> 复制所有子实体 -> entmake ENDBLK
;; 成功返回 new-name，失败返回 nil
;; ============================================================
(defun abbt-copy-block (src-name new-name / tbl ent edata flags ok)
  (setq tbl (tblsearch "block" src-name))
  (if (null tbl)
    nil
    (progn
      ;; 清除"匿名块"标志位(bit 0)，保留其他标志（如属性标志 bit 1）
      (setq flags (logand (cdr (assoc 70 tbl)) (~ 1)))
      ;; 创建块头
      (if (null (entmake
                  (list
                    (cons 0 "BLOCK")
                    (cons 2 new-name)
                    (cons 70 flags)
                    (cons 10 (cdr (assoc 10 tbl)))
                    (cons 3 new-name)
                  )))
        nil
        (progn
          ;; 复制所有子实体（剥离实体名/句柄/所有者字段）
          (setq ok T)
          (setq ent (cdr (assoc -2 tbl)))
          (while (and ent ok)
            (setq edata (entget ent))
            (setq edata (vl-remove (assoc -1 edata) edata))
            (setq edata (vl-remove (assoc 5 edata) edata))
            (setq edata (vl-remove (assoc 330 edata) edata))
            (if (null (entmake edata))
              (setq ok nil)
              (setq ent (entnext ent))
            )
          )
          (if ok
            (progn
              (entmake '((0 . "ENDBLK")))
              new-name
            )
            nil
          )
        )
      )
    )
  )
)

;; ============================================================
;; 主命令 abbt: 按文本内容自动改名插入块
;; 流程: 选择图元(支持预选) -> 输入块名 -> 检测块 -> 收集文本 -> 复制块并插入
;; ============================================================
(defun c:abbt (/ *error* cmdecho-orig ss blockname blkdef layer i ent entdata enttype txtstr coords text-list new-name use-blk count skipped)
  (defun *error* (msg)
    (setvar "cmdecho" cmdecho-orig)
    (if (and msg (/= msg "Function cancelled") (/= msg "quit / exit abort"))
      (princ (strcat "\n错误: " msg))
    )
    (princ)
  )
  (setq cmdecho-orig (getvar "cmdecho"))
  (setvar "cmdecho" 0)

  ;; 步骤1: 选择图元（支持先选后执行，或执行后选择）
  (setq ss (ssget "_I"))
  (if ss
    (princ (strcat "\n已使用预选图元: " (itoa (sslength ss)) " 个"))
    (progn
      (princ "\n请框选需要处理的图元：")
      (setq ss (ssget))
    )
  )
  (if (or (null ss) (= (sslength ss) 0))
    (progn
      (alert "未选择任何图元")
      (setvar "cmdecho" cmdecho-orig)
      (princ)
    )
    (progn
      ;; 步骤2: 输入块名
      (setq blockname (getstring T "\n请输入需要插入的块名称："))
      (if (= blockname "")
        (progn
          (alert "未输入块名称")
          (setvar "cmdecho" cmdecho-orig)
          (princ)
        )
        (progn
          ;; 步骤3: 检测块是否存在
          (setq blkdef (tblsearch "block" blockname))
          (if (null blkdef)
            (progn
              (alert (strcat "找不到块对象 \"" blockname "\""))
              (setvar "cmdecho" cmdecho-orig)
              (princ)
            )
            (progn
              ;; 步骤4: 收集所有文本对象 (内容 . 坐标)
              (setq layer (getvar "clayer"))
              (setq text-list '())
              (setq i 0)
              (repeat (sslength ss)
                (setq ent (ssname ss i))
                (setq entdata (entget ent))
                (setq enttype (cdr (assoc 0 entdata)))
                (cond
                  ((= enttype "TEXT")
                   (setq txtstr (cdr (assoc 1 entdata)))
                   ;; 水平(72)或垂直(73)对齐非默认时，使用对齐点(11)，否则用插入点(10)
                   (if (or
                         (and (assoc 72 entdata) (/= (cdr (assoc 72 entdata)) 0))
                         (and (assoc 73 entdata) (/= (cdr (assoc 73 entdata)) 0))
                       )
                     (setq coords (cdr (assoc 11 entdata)))
                     (setq coords (cdr (assoc 10 entdata)))
                   )
                   (setq text-list (cons (cons txtstr coords) text-list))
                  )
                  ((= enttype "MTEXT")
                   (setq txtstr (strip-mtext-format (cdr (assoc 1 entdata))))
                   (setq coords (cdr (assoc 10 entdata)))
                   (setq text-list (cons (cons txtstr coords) text-list))
                  )
                )
                (setq i (1+ i))
              )

              (if (null text-list)
                (progn
                  (alert "所选图元中未找到文本对象")
                  (setvar "cmdecho" cmdecho-orig)
                  (princ)
                )
                (progn
                  ;; 步骤5: 遍历文本对象，复制块并插入
                  (setq count 0)
                  (setq skipped 0)
                  (foreach item text-list
                    (setq txtstr (car item))
                    (setq coords (cdr item))
                    (setq new-name (abbt-sanitize-name txtstr))
                    (if (= new-name "")
                      ;; 空内容跳过
                      (setq skipped (1+ skipped))
                      (progn
                        ;; 确定使用的块名：原块 / 已存在同名块 / 新建副本
                        (cond
                          ((= new-name blockname)
                           ;; 文本内容与原块名相同，直接用原块
                           (setq use-blk blockname))
                          ((tblsearch "block" new-name)
                           ;; 同名块已存在（可能是上次运行创建的），直接复用
                           (setq use-blk new-name))
                          ((abbt-copy-block blockname new-name)
                           ;; 新建副本成功
                           (setq use-blk new-name))
                          (T
                           ;; 新建失败，回退用原块
                           (princ (strcat "\n警告: 无法创建块 \"" new-name "\"，改用原块 \"" blockname "\""))
                           (setq use-blk blockname))
                        )
                        ;; 在当前图层插入块
                        (entmake (list
                                   (cons 0 "INSERT")
                                   (cons 8 layer)
                                   (cons 2 use-blk)
                                   (cons 10 coords)
                                   (cons 41 1.0)
                                   (cons 42 1.0)
                                   (cons 43 1.0)
                                   (cons 50 0.0)
                                 ))
                        (setq count (1+ count))
                      )
                    )
                  )
                  ;; 结果报告
                  (princ (strcat "\n已插入 " (itoa count) " 个块（基于 \"" blockname "\"，按文本内容自动改名）"))
                  (if (> skipped 0)
                    (princ (strcat "\n跳过 " (itoa skipped) " 个空内容文本对象"))
                  )
                  (alert (strcat "已插入 " (itoa count) " 个块\n"
                                 "基于块 \"" blockname "\"\n"
                                 "按文本内容自动改名"
                                 (if (> skipped 0) (strcat "\n跳过 " (itoa skipped) " 个空内容文本") "")))
                )
              )
            )
          )
        )
      )
      (setvar "cmdecho" cmdecho-orig)
      (princ)
    )
  )
)

(princ "\n命令 abbt 已加载。输入 abbt 启动命令。")
(princ)
