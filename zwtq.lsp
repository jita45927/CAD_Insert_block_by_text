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
;; 检查字符串是否含有中文字符 (GBK 双字节字符)
;; GBK 首字节: 0x81-0xFE (129-254)
;; GBK 尾字节: 0x40-0xFE (64-254), 不含 0x7F (127)
;; 返回: T=含有中文, nil=不含中文
;; ============================================================
(defun has-chinese-p (s / i n b1 b2 found)
  (setq i 1 n (strlen s) found nil)
  (while (and (<= i n) (not found))
    (setq b1 (ascii (substr s i 1)))
    (if (and (>= b1 129) (<= b1 254))
      (progn
        (setq i (1+ i))
        (if (<= i n)
          (progn
            (setq b2 (ascii (substr s i 1)))
            (if (and (>= b2 64) (<= b2 254) (/= b2 127))
              (setq found T)
            )
          )
        )
      )
      (setq i (1+ i))
    )
  )
  found
)

;; ============================================================
;; 检查字符串是否只含中文字符 (允许空格)
;; 返回 T 的条件: 至少含一个中文, 且无 ASCII 字符 (空格除外)
;; ============================================================
(defun only-chinese-p (s / i n b1 b2 has-cn has-other)
  (setq i 1 n (strlen s) has-cn nil has-other nil)
  (while (and (<= i n) (not has-other))
    (setq b1 (ascii (substr s i 1)))
    (if (and (>= b1 129) (<= b1 254))
      (progn
        (setq i (1+ i))
        (if (<= i n)
          (progn
            (setq b2 (ascii (substr s i 1)))
            (if (and (>= b2 64) (<= b2 254) (/= b2 127))
              (progn
                (setq has-cn T)
                (setq i (1+ i))
              )
              (setq has-other T)
            )
          )
          (setq has-other T)
        )
      )
      (if (= b1 32)
        (setq i (1+ i))
        (setq has-other T)
      )
    )
  )
  (and has-cn (not has-other))
)

;; ============================================================
;; 主命令 zwtq: 中文文本提取
;; 流程: 选择图元(支持预选) -> 选择模式(A/B) -> 提取到当前图层
;; ============================================================
(defun c:zwtq (/ *error* cmdecho-orig ss choice layer i ent entdata enttype txtstr count mode match)
  (defun *error* (msg)
    (setvar "cmdecho" cmdecho-orig)
    (if (and msg (/= msg "Function cancelled") (/= msg "quit / exit abort"))
      (princ (strcat "\n错误: " msg))
    )
    (princ)
  )
  (setq cmdecho-orig (getvar "cmdecho"))
  (setvar "cmdecho" 0)

  ;; 步骤1: 选择图元 (支持先选后执行，或执行后选择)
  (setq ss (ssget "_I"))
  (if ss
    (princ (strcat "\n已使用预选图元: " (itoa (sslength ss)) " 个"))
    (progn
      (princ "\n请框选图形：")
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
      ;; 步骤2: 询问提取选项
      (setq choice (strcase (substr (getstring "\n提取选项 [A-含有中文/B-只有中文]: ") 1 1)))
      (if (and (/= choice "A") (/= choice "B"))
        (progn
          (alert "请输入 A 或 B")
          (setvar "cmdecho" cmdecho-orig)
          (princ)
        )
        (progn
          ;; 步骤3: 遍历图元，提取中文文本到当前图层
          (setq layer (getvar "clayer"))
          (setq mode choice)
          (setq count 0)
          (setq i 0)
          (repeat (sslength ss)
            (setq ent (ssname ss i))
            (setq entdata (entget ent))
            (setq enttype (cdr (assoc 0 entdata)))
            (if (or (= enttype "TEXT") (= enttype "MTEXT"))
              (progn
                ;; 获取文本内容 (MTEXT 需剥离格式码)
                (if (= enttype "MTEXT")
                  (setq txtstr (strip-mtext-format (cdr (assoc 1 entdata))))
                  (setq txtstr (cdr (assoc 1 entdata)))
                )
                ;; 根据模式检测中文
                (if (= mode "A")
                  (setq match (has-chinese-p txtstr))
                  (setq match (only-chinese-p txtstr))
                )
                ;; 匹配则修改图层为当前图层
                (if match
                  (progn
                    (setq entdata (subst (cons 8 layer) (assoc 8 entdata) entdata))
                    (entmod entdata)
                    (setq count (1+ count))
                  )
                )
              )
            )
            (setq i (1+ i))
          )
          ;; 结果报告
          (princ (strcat "\n已提取 " (itoa count) " 个文本对象到当前图层 \"" layer "\""))
          (alert (strcat "已提取 " (itoa count) " 个文本对象到当前图层\n模式: " (if (= mode "A") "含有中文" "只有中文")))
        )
      )
      (setvar "cmdecho" cmdecho-orig)
      (princ)
    )
  )
)

(princ "\n命令 zwtq 已加载。输入 zwtq 启动命令。")
(princ)
