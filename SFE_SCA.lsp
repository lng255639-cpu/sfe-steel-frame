;;; ===================================================================
;;;  SFE_SCA.lsp    鋼構架立面圖 (有畫間柱版)
;;;
;;;  指令 : SFES       圖面單位 : cm        檔案編碼 : Big5 (ANSI)
;;;  適用 : AutoCAD 2000 以上, 只用基本 AutoLISP, 不需 ActiveX
;;;
;;;  輸入順序 (編號同需求圖) :
;;;    1. RC柱頭寬度, RC柱頭頂高程
;;;    2. 柱頭有無包覆至1F
;;;    3. 鋼柱強軸或弱軸 (強軸輸入翼鈑厚, 弱軸在柱中心畫虛線)
;;;    4. 1F高程, 樓層數, 各層高程
;;;    5. 跨數, 跨距
;;;    6. 各層板厚
;;;    7. 各層梁深, 梁翼鈑厚, 梁編號
;;;    8. 間柱寬度, 編號, 柱底高程, 位置
;;;    最後指定插入點 = 最左柱中心線與 +0 高程線的交點
;;;
;;;  * 直接按 Enter 採用 < > 內的值, 並會記住上次輸入
;;;  * 樓高, 跨距, 板厚可一次輸入多個, 例 : 905,3@910,900
;;;  * 柱或梁編號輸入 . 表示不標註
;;;  * 圖層, 字型, 標註型式 : 圖內已有就沿用, 沒有才自動建立
;;;  * 間柱畫在跨中, 由柱底 (或下層梁頂) 到上層梁底, 梁內畫加勁板
;;;  * 不畫間柱請用 SFE.lsp (指令 SFE). 兩個可同時載入, 輸入值共用
;;; ===================================================================

;; ---------- 可自行修改的設定 ----------
(setq *sfs-scale* 100.0)            ; 出圖比例 1/100, 文字與標註隨它縮放
                                    ; (圖面單位若為 mm 則改為 1000.0)

(setq *sfs-rib* 1.0)                ; 間柱處梁內加勁板厚, 0 = 不畫
                                    ; (圖面單位若為 mm 則改為 10.0)

(setq *sfs-layers*                  ; (圖層 . 顏色)
  '(("c7"     . 7)                  ; 鋼柱, 間柱
    ("c3"     . 3)                  ; RC柱頭
    ("c6"     . 6)                  ; 柱頭包覆, 間柱處加勁板
    ("beam"   . 4)                  ; 梁, 弱軸柱與間柱中心虛線
    ("c1"     . 1)                  ; 樓層線
    ("GRID"   . 11)                 ; 軸線
    ("SYM"    . 3)                  ; 軸線編號
    ("DIM"    . 4)                  ; 標註, 高程符號
    ("bm"     . 7)                  ; 文字
    ("labels" . 15)))               ; 引線箭頭

;; ---------- 上次輸入值 (第一次使用時 = 需求圖的數值) ----------
(foreach d
  '((*sfe-pw* . 80.0)               ; RC柱頭寬度
    (*sfe-pe* . -25.0)              ; RC柱頭頂高程
    (*sfe-wr* . "Y")                ; 包覆 : Y 全部有, N 全部無, P 部分無
    (*sfe-ax* . "S")                ; 軸向 : S 全強軸, W 全弱軸, P 部分弱軸
    (*sfe-ch* . 40.0)               ; 強軸柱寬 (柱深)
    (*sfe-ct* . 2.0)                ; 強軸柱翼鈑厚
    (*sfe-cb* . 40.0)               ; 弱軸柱寬 (翼鈑寬)
    (*sfe-cm* . "SC1")              ; 柱編號
    (*sfe-e1* . 20.0)               ; 1F高程
    (*sfe-nf* . 3)                  ; 1F以上樓層數
    (*sfe-fn* "2F" "RF" "PF")       ; 樓層名稱
    (*sfe-hm* . "H")                ; H 輸入樓高, L 輸入累計高程
    (*sfe-fh* 540.0 520.0 340.0)    ; 各層樓高
    (*sfe-ns* . 5)                  ; 跨數
    (*sfe-gn* . "A")                ; 軸線編號
    (*sfe-sp* 905.0 910.0 910.0 910.0 900.0)
    (*sfe-ts* 15.0 15.0 15.0)       ; 各層板厚
    (*sfe-gw* . 20.0)               ; 間柱寬
    (*sfe-gm* . "SCA")              ; 間柱編號
    (*sfe-gp* . "A")                ; 間柱位置 : A 有梁的跨都畫, P 逐層指定
    (*sfe-bm*                       ; 各層梁 : (樓層 方式 跨號 各跨梁)
      ("2F" "A" ""  ((48.8 1.8 "2SB1") (48.8 1.8 "2SB1") (48.8 1.8 "2SB1")
                     (48.8 1.8 "2SB1") (48.8 1.8 "2SB1")))
      ("RF" "A" ""  ((48.8 1.8 "RSB1") (48.8 1.8 "RSB1") (48.8 1.8 "RSB1")
                     (48.8 1.8 "RSB1") (48.8 1.8 "RSB1")))
      ("PF" "P" "3" (nil nil (34.0 1.4 "PSB2") nil nil))))
  (if (null (eval (car d))) (set (car d) (cdr d))))

;; ===================================================================
;;  字串與數值工具
;; ===================================================================

;; 數字轉字串, 去掉小數尾端的 0
(defun sfs:num (x / s)
  (setq s (rtos x 2 3))
  (if (wcmatch s "*`.*")
    (progn
      (while (= (substr s (strlen s)) "0")
        (setq s (substr s 1 (1- (strlen s)))))
      (if (= (substr s (strlen s)) ".")
        (setq s (substr s 1 (1- (strlen s)))))))
  s)

;; 高程文字 : +20  -25  +0
(defun sfs:sgn (x)
  (strcat (if (< x 0.0) "" "+") (sfs:num x)))

;; 字元 c 在字串 s 的位置, 找不到傳回 nil
(defun sfs:pos (c s / i)
  (setq i 1)
  (while (and (<= i (strlen s)) (/= (substr s i 1) c))
    (setq i (1+ i)))
  (if (<= i (strlen s)) i))

;; 以逗號, 分號或空白分割字串
(defun sfs:split (s / i c w r)
  (setq i 1 w "")
  (repeat (strlen s)
    (setq c (substr s i 1) i (1+ i))
    (if (member c '("," ";" " "))
      (if (/= w "") (setq r (cons w r) w ""))
      (setq w (strcat w c))))
  (if (/= w "") (setq r (cons w r)))
  (reverse r))

(defun sfs:join (l / s)
  (setq s (if l (car l) ""))
  (foreach x (cdr l) (setq s (strcat s "," x)))
  s)

;; "905,3@910" -> (905.0 910.0 910.0 910.0), 格式錯誤傳回 nil
(defun sfs:parse (s / p n v r bad)
  (foreach w (sfs:split s)
    (setq p (sfs:pos "@" w)
          n (if p (atoi (substr w 1 (1- p))) 1)
          v (distof (if p (substr w (1+ p)) w) 2))
    (if (and v (< 0 n 1000))
      (repeat n (setq r (cons v r)))
      (setq bad T)))
  (if bad nil (reverse r)))

;; "3" "2-4" "1,3" -> 跨號表, 超出範圍傳回 nil
(defun sfs:bays (s n / p a b r bad)
  (foreach w (sfs:split s)
    (setq p (sfs:pos "-" w)
          a (atoi (if p (substr w 1 (1- p)) w))
          b (if p (atoi (substr w (1+ p))) a))
    (if (<= 1 a b n)
      (while (<= a b) (setq r (cons a r) a (1+ a)))
      (setq bad T)))
  (if bad nil r))

;; (540 520 340) -> (540 1060 1400)
(defun sfs:accum (l / v)
  (setq v 0.0)
  (mapcar '(lambda (x) (setq v (+ v x))) l))

;; (540 1060 1400) -> (540 520 340)
(defun sfs:diff (l / v d)
  (setq v 0.0)
  (mapcar '(lambda (x) (setq d (- x v) v x) d) l))

;; 表中第一個不是 nil 的元素
(defun sfs:first (l)
  (while (and l (null (car l))) (setq l (cdr l)))
  (car l))

;; ---------- 軸線編號 ----------
;; 結尾數字的起始位置 (無數字時 = 最後一個字)
(defun sfs:tail (s / i)
  (setq i (strlen s))
  (while (and (> i 0) (wcmatch (substr s i 1) "#")) (setq i (1- i)))
  (if (< i (strlen s)) (1+ i) i))

(defun sfs:order (s / w)
  (setq w (substr s (sfs:tail s)))
  (if (wcmatch w "#*") (atoi w) (ascii w)))

;; 下一個編號 : A -> B , 1 -> 2 , X1 -> X2 (d = 1 或 -1)
(defun sfs:next (s d / i v)
  (setq i (sfs:tail s) v (+ (sfs:order s) d))
  (strcat (substr s 1 (1- i))
          (if (wcmatch (substr s i) "#*") (itoa v) (chr v))))

;; 補足 n 個軸線編號, 例 "A" -> A B C.. , "6,5" -> 6 5 4..
(defun sfs:axes (s n / l d)
  (setq l (reverse (sfs:split s)))
  (if (null l) (setq l (list "A")))
  (setq d (if (and (cadr l) (< (sfs:order (car l)) (sfs:order (cadr l)))) -1 1))
  (while (< (length l) n) (setq l (cons (sfs:next (car l) d) l)))
  (while (> (length l) n) (setq l (cdr l)))
  (reverse l))

;; ---------- 梁編號隨樓層變更 : 2F 的 2SB1 -> RF 的 RSB1 ----------
(defun sfs:prefix (f)
  (if (wcmatch f "*[0-9A-Za-z]F") (substr f 1 (1- (strlen f))) f))

(defun sfs:remark (m from to / p)
  (setq p (sfs:prefix from))
  (if (= (substr m 1 (strlen p)) p)
    (strcat (sfs:prefix to) (substr m (1+ (strlen p))))
    m))

;; ===================================================================
;;  輸入
;; ===================================================================

(defun sfs:real (msg def bits / v)
  (initget bits)
  (setq v (getreal (strcat "\n" msg " <" (sfs:num def) ">: ")))
  (if v v def))

(defun sfs:int (msg def / v)
  (initget 6)
  (setq v (getint (strcat "\n" msg " <" (itoa def) ">: ")))
  (if v v def))

(defun sfs:kw (msg keys def / v)
  (initget keys)
  (setq v (getkword (strcat "\n" msg " <" def ">: ")))
  (if v v def))

(defun sfs:str (msg def sp / v)
  (setq v (getstring sp (strcat "\n" msg (if (= def "") "" (strcat " <" def ">")) ": ")))
  (if (= v "") def v))

;; 翼鈑厚 : 兩片翼鈑不可超過全深
(defun sfs:flange (msg def dep / v)
  (setq v (sfs:real msg def 4))
  (while (>= (* 2.0 v) dep)
    (princ "\n   翼鈑厚太大, 請重新輸入.")
    (setq v (sfs:real msg def 4)))
  v)

;; 依序輸入 n 個數值, 每次可輸入一個或多個
;; lo = 第一個值的下限 , lo2 = 其餘的下限 (nil 表示須大於前一個值)
(defun sfs:reals (labs defs n lo lo2 / i r s v d keep typed)
  (setq i 0 keep (and *sfe-ran* (= (length defs) n)))
  (while (< i n)
    (setq d (cond ((and typed (not keep)) (car r))
                  ((nth i defs))
                  ((car r))
                  (T 0.0)))
    ;; 累計高程須遞增 : 預設不合理時, 以與下一層相同的樓高推算
    (if (and r (null lo2) (<= d (car r)))
      (setq d (- (* 2.0 (car r)) (if (cdr r) (cadr r) 0.0))))
    (setq s (getstring T (strcat "\n" (nth i labs) " <" (sfs:num d) ">: "))
          v (if (= s "") (list d) (sfs:parse s)))
    (if (null v) (princ "\n   格式錯誤, 例 : 910 或 905,3@910,900"))
    (while (and v (< i n))
      (if (> (car v) (cond ((null r) lo) (lo2) (T (car r))))
        (setq typed (or typed (/= s ""))
              r (cons (car v) r) i (1+ i) v (cdr v))
        (progn
          (princ (strcat "\n   " (sfs:num (car v)) " 不合理, 請重新輸入."))
          (setq v nil)))))
  (reverse r))

;; 以軸號挑選柱
(defun sfs:pick (msg axes old / all l bad r)
  (setq all (mapcar 'strcase axes))
  (foreach x old (if (member x all) (setq l (cons x l))))
  (setq old (reverse l))
  (while (null r)
    (setq l (sfs:split (strcase (sfs:str msg (sfs:join old) T))) bad nil)
    (foreach x l (if (not (member x all)) (setq bad x)))
    (cond ((null l) (princ "\n   請至少輸入一個軸號."))
          (bad (princ (strcat "\n   沒有 " bad " 軸.")))
          (T (setq r l))))
  r)

;; 一支梁 : (梁深 翼鈑厚 編號) , 逐跨輸入時梁深 0 = 無梁
(defun sfs:askbeam (lab ref zero / d)
  (setq d (sfs:real (strcat lab "梁深" (if zero " (0=無梁)" ""))
                    (car ref) (if zero 4 6)))
  (if (> d 0.0)
    (list d
          (sfs:flange (strcat lab "梁翼鈑厚") (cadr ref) d)
          (sfs:str (strcat lab "梁編號") (caddr ref) nil))))

;; 一層的梁. m = 上次本層資料 , prev = 剛輸入的下一層資料
(defun sfs:askfloor (m prev name / same src ref md bs sel one i lst)
  (setq same (and m (= (length (cadddr m)) nb) (or *sfe-ran* (not chg)))
        src  (cond (same m) (prev) (T m))
        ref  (sfs:first (cadddr src))
        ref  (if ref
               (list (car ref) (cadr ref)
                     (sfs:remark (caddr ref) (car src) name))
               (list 48.8 1.8 (strcat (sfs:prefix name) "SB1")))
        bs   (if same (caddr m) "")
        md   (sfs:kw (strcat "7. " name " 梁 [全部跨(A)/部分跨(P)/逐跨輸入(E)]")
                     "A P E" (if same (cadr m) "A")))
  (if (= md "E")
    (progn
      (setq i 0 bs "")
      (repeat nb
        (setq one (if same (nth i (cadddr m)))
              one (sfs:askbeam
                    (strcat "   " name " 第" (itoa (1+ i)) "跨 " (nth i gl) "-"
                            (nth (1+ i) gl) " ")
                    (if one one ref) T)
              lst (cons one lst)
              i   (1+ i))
        (if one (setq ref one))))
    (progn
      (if (= md "P")
        (while (null sel)
          (setq bs  (sfs:str "   有梁的跨號 (例 3 或 2-4)" bs T)
                sel (sfs:bays bs nb))
          (if (null sel)
            (progn
              (princ (strcat "\n   跨號須為 1 到 " (itoa nb) "."))
              (setq bs ""))))
        (setq bs ""))
      (setq one (sfs:askbeam (strcat "   " name " ") ref nil) i 0)
      (repeat nb
        (setq i (1+ i)
              lst (cons (if (or (= md "A") (member i sel)) one) lst)))))
  (setq lst (reverse lst))
  (if (not (equal (list md bs lst) (cdr m) 0.0001)) (setq chg T))
  (list name md bs lst))

;; 樓層名稱預設 : 2F 3F .. RF
(defun sfs:floors (n old / i l s)
  (if (/= (length old) n)
    (progn
      (setq i 1 old nil)
      (repeat (1- n) (setq i (1+ i) old (cons (strcat (itoa i) "F") old)))
      (setq old (reverse (cons "RF" old)))))
  (setq l (sfs:split (sfs:str "   樓層名稱, 由下而上" (sfs:join old) T)) i -1)
  (mapcar '(lambda (x) (setq i (1+ i)) (if (setq s (nth i l)) s x)) old))

;; 各層梁下有間柱的跨號 (上方沒有梁的跨不畫)
(defun sfs:posts (/ i j a all def s r new out)
  (setq i 0 a "1F")
  (foreach b bl
    (setq j 0 all nil s "")
    (foreach x b
      (setq j (1+ j))
      (if x (setq all (cons j all))))
    (setq all (reverse all) r all)
    (if (and all (= *sfe-gp* "P"))
      (progn
        ;; 跨數相同時預設為上次的跨號, 否則為所有有梁的跨
        (setq r   nil
              def (if (and *sfe-gb* (= (car *sfe-gb*) nb)) (nth i (cdr *sfe-gb*))))
        (if (not (and def (or (= def "0") (sfs:bays def nb))))
          (setq def (sfs:join (mapcar 'itoa all))))
        (while (and (null r) (/= s "0"))
          (setq s (sfs:str (strcat "   " a "-" (nth i *sfe-fn*)
                                   " 間柱的跨號 (例 1-3,5 ; 0=無)")
                           def T)
                r (sfs:bays s nb))
          (if (and (null r) (/= s "0"))
            (princ (strcat "\n   跨號須為 1 到 " (itoa nb) ", 或輸入 0."))))
        (foreach x (reverse r)
          (if (not (member x all))
            (princ (strcat "\n   第" (itoa x) "跨上方無梁, 不畫間柱."))))))
    (setq out (cons r out)
          new (cons s new)
          a   (nth i *sfe-fn*)
          i   (1+ i)))
  (if (= *sfe-gp* "P") (setq *sfe-gb* (cons nb (reverse new))))
  (reverse out))

(defun sfs:input (/ labs i a lo prev new)
  ;; 1. RC柱頭
  (setq *sfe-pw* (sfs:real "1. RC柱頭寬度" *sfe-pw* 6)
        *sfe-pe* (sfs:real "   RC柱頭頂高程 (相對 +0)" *sfe-pe* 0))
  ;; 2. 包覆
  (setq *sfe-wr* (sfs:kw "2. 柱頭包覆至1F [全部有(Y)/全部無(N)/部分無(P)]"
                         "Y N P" *sfe-wr*))
  (if (= *sfe-wr* "P") (princ "\n   (輸入跨距後再指定哪幾支)"))
  ;; 3. 鋼柱
  (setq *sfe-ax* (sfs:kw "3. 鋼柱方向 [全部強軸(S)/全部弱軸(W)/部分弱軸(P)]"
                         "S W P" *sfe-ax*))
  (if (= *sfe-ax* "P") (princ "\n   (輸入跨距後再指定哪幾支)"))
  (if (/= *sfe-ax* "W")
    (setq *sfe-ch* (sfs:real "   強軸柱寬 (柱深)" *sfe-ch* 6)
          *sfe-ct* (sfs:flange "   強軸柱翼鈑厚" *sfe-ct* *sfe-ch*)))
  (if (/= *sfe-ax* "S")
    (setq *sfe-cb* (sfs:real "   弱軸柱寬 (翼鈑寬)" *sfe-cb* 6)))
  (setq *sfe-cm* (sfs:str "   鋼柱編號" *sfe-cm* nil))
  ;; 4. 樓層
  (setq *sfe-e1* (sfs:real "4. 1F高程 (相對 +0)" *sfe-e1* 0)
        *sfe-nf* (sfs:int "   1F以上樓層數 (例 2F,RF,PF 為 3)" *sfe-nf*)
        nf       *sfe-nf*
        *sfe-fn* (sfs:floors nf *sfe-fn*)
        *sfe-hm* (sfs:kw "   樓層高程輸入方式 [各層樓高(H)/累計高程(L)]"
                         "H L" *sfe-hm*)
        lo       (max 0.0 *sfe-e1* *sfe-pe*))
  (if (= *sfe-hm* "H")
    (setq a        "+0"
          labs     (mapcar '(lambda (x / s)
                              (setq s (strcat "   " x " 樓高 (自 " a " 起算)") a x)
                              s)
                           *sfe-fn*)
          *sfe-fh* (sfs:reals labs *sfe-fh* nf lo 0.0)
          fe       (sfs:accum *sfe-fh*))
    (setq labs     (mapcar '(lambda (x) (strcat "   " x " 高程 (相對 +0)")) *sfe-fn*)
          fe       (sfs:reals labs (sfs:accum *sfe-fh*) nf lo nil)
          *sfe-fh* (sfs:diff fe)))
  ;; 5. 跨距
  (setq *sfe-ns* (sfs:int "5. 跨數" *sfe-ns*)
        nb       *sfe-ns*
        *sfe-gn* (sfs:str "   軸線編號, 由左至右 (例 A 或 1 或 6,5 遞減)" *sfe-gn* T)
        gl       (sfs:axes *sfe-gn* (1+ nb))
        i        0
        labs     (mapcar '(lambda (x y)
                            (setq i (1+ i))
                            (strcat "   第" (itoa i) "跨 " x "-" y " 跨距"))
                         gl (cdr gl)))
  (if (> nb 1) (princ "\n   (可一次輸入多跨, 例 905,3@910,900)"))
  (setq *sfe-sp* (sfs:reals labs *sfe-sp* nb 0.0 0.0)
        xs       (cons 0.0 (sfs:accum *sfe-sp*)))
  (if (= *sfe-wr* "P")
    (setq *sfe-wx* (sfs:pick "2. 無包覆柱的軸號 (例 B,D)" gl *sfe-wx*)))
  (if (= *sfe-ax* "P")
    (setq *sfe-xx* (sfs:pick "3. 弱軸柱的軸號 (例 B,D)" gl *sfe-xx*)))
  (setq wl (mapcar '(lambda (x)
                      (if (= *sfe-wr* "P")
                        (not (member (strcase x) *sfe-wx*))
                        (= *sfe-wr* "Y")))
                   gl)
        al (mapcar '(lambda (x)
                      (if (= *sfe-ax* "P")
                        (not (member (strcase x) *sfe-xx*))
                        (= *sfe-ax* "S")))
                   gl))
  ;; 6. 板厚
  (setq a        "6. "
        labs     (mapcar '(lambda (x / s)
                            (setq s (strcat a x " 板厚") a "   ")
                            s)
                         *sfe-fn*)
        *sfe-ts* (sfs:reals labs *sfe-ts* nf -0.001 -0.001)
        ts       *sfe-ts*)
  ;; 7. 梁
  (setq i 0)
  (foreach x *sfe-fn*
    (setq prev (sfs:askfloor (nth i *sfe-bm*) prev x)
          new  (cons prev new)
          i    (1+ i)))
  (setq *sfe-bm* (reverse new)
        bl       (mapcar 'cadddr *sfe-bm*))
  ;; 8. 間柱 (柱底高程預設 = RC柱頭頂高程)
  (setq *sfe-gw* (sfs:real "8. 間柱寬度" *sfe-gw* 6)
        *sfe-gm* (sfs:str "   間柱編號" *sfe-gm* nil)
        ge       (sfs:real "   間柱底高程 (相對 +0)" (if *sfe-ge* *sfe-ge* *sfe-pe*) 0)
        *sfe-ge* (if (equal ge *sfe-pe* 0.001) nil ge)
        *sfe-gp* (sfs:kw "   間柱位置 [有梁的跨都畫(A)/逐層指定跨號(P)]"
                         "A P" *sfe-gp*)
        pl       (sfs:posts)))

;; ===================================================================
;;  圖層, 線型, 字型, 標註型式 (已存在者不更動)
;; ===================================================================

(defun sfs:layer (name col)
  (if (null (tblsearch "LAYER" name))
    (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                   '(100 . "AcDbLayerTableRecord") (cons 2 name)
                   '(70 . 0) (cons 62 col) '(6 . "Continuous")))))

;; 傳回 (線型 . 圖元線型比例). len = 一個循環在圖上的長度 cm,
;; 因此不受圖檔 LTSCALE 或 acad.lin / acadiso.lin 不同的影響
(defun sfs:ltype (name desc pat len / e tot)
  (if (null (tblsearch "LTYPE" name))
    (entmake
      (append
        (list '(0 . "LTYPE") '(100 . "AcDbSymbolTableRecord")
              '(100 . "AcDbLinetypeTableRecord") (cons 2 name) '(70 . 0)
              (cons 3 desc) '(72 . 65) (cons 73 (length pat))
              (cons 40 (apply '+ (mapcar 'abs pat))))
        (apply 'append
               (mapcar '(lambda (x) (list (cons 49 x) '(74 . 0))) pat)))))
  (setq e   (tblsearch "LTYPE" name)
        tot (cdr (assoc 40 e)))
  (if (and tot (> tot 0.0))
    (cons name (/ (* len sc) (* tot (getvar "LTSCALE"))))))

(defun sfs:style (name)
  (if (null (tblsearch "STYLE" name))
    (entmake (list '(0 . "STYLE") '(100 . "AcDbSymbolTableRecord")
                   '(100 . "AcDbTextStyleTableRecord") (cons 2 name)
                   '(70 . 0) '(40 . 0.0) '(41 . 0.8) '(50 . 0.0) '(71 . 0)
                   (cons 42 th) '(3 . "simplex.shx") '(4 . "chineset.shx"))))
  (if (tblsearch "STYLE" name) name (getvar "TEXTSTYLE")))

;; x = (標註變數 . 值). 舊版沒有的變數略過 ; 空字串須以 "." 設定
(defun sfs:setdim (x)
  (if (and (getvar (car x)) (/= (getvar (car x)) (cdr x)))
    (setvar (car x) (if (= (cdr x) "") "." (cdr x)))))

;; 標註型式 : 建立後還原原本的型式, 以及使用者設定的替代值
(defun sfs:dimstyle (name vars / old sav)
  (if (null (tblsearch "DIMSTYLE" name))
    (progn
      (setq old (getvar "DIMSTYLE")
            sav (mapcar '(lambda (x) (cons x (getvar x)))
                  '("DIMADEC" "DIMALT" "DIMALTD" "DIMALTF" "DIMALTRND" "DIMALTTD"
                    "DIMALTTZ" "DIMALTU" "DIMALTZ" "DIMAPOST" "DIMASZ" "DIMATFIT"
                    "DIMAUNIT" "DIMAZIN" "DIMBLK" "DIMBLK1" "DIMBLK2" "DIMCEN"
                    "DIMCLRD" "DIMCLRE" "DIMCLRT" "DIMDEC" "DIMDLE" "DIMDLI"
                    "DIMDSEP" "DIMEXE" "DIMEXO" "DIMFRAC" "DIMFXL" "DIMFXLON"
                    "DIMGAP" "DIMJUST" "DIMLDRBLK" "DIMLFAC" "DIMLIM" "DIMLUNIT"
                    "DIMLWD" "DIMLWE" "DIMPOST" "DIMRND" "DIMSAH" "DIMSCALE"
                    "DIMSD1" "DIMSD2" "DIMSE1" "DIMSE2" "DIMSOXD" "DIMTAD"
                    "DIMTDEC" "DIMTFAC" "DIMTFILL" "DIMTFILLCLR" "DIMTIH" "DIMTIX"
                    "DIMTM" "DIMTMOVE" "DIMTOFL" "DIMTOH" "DIMTOL" "DIMTOLJ"
                    "DIMTP" "DIMTSZ" "DIMTVP" "DIMTXSTY" "DIMTXT" "DIMTZIN"
                    "DIMUPT" "DIMZIN")))
      ;; 會影響外觀的變數全部指定, 不沿用目前型式 (例 ISO-25 的小數點是逗號)
      (sfs:setdim (cons "DIMSCALE" (* 100.0 sc)))
      (foreach x '(("DIMDSEP" . ".") ("DIMPOST" . "") ("DIMLFAC" . 1.0)
                   ("DIMLUNIT" . 2)  ("DIMZIN" . 8)   ("DIMALT" . 0)
                   ("DIMTOL" . 0)    ("DIMLIM" . 0)   ("DIMSAH" . 0)
                   ("DIMTSZ" . 0.0)  ("DIMTIH" . 0)   ("DIMTOH" . 0)
                   ("DIMJUST" . 0)   ("DIMTVP" . 0.0) ("DIMATFIT" . 3)
                   ("DIMSD1" . 0)    ("DIMSD2" . 0)   ("DIMSE1" . 0)
                   ("DIMSE2" . 0)    ("DIMSOXD" . 0)  ("DIMUPT" . 0)
                   ("DIMDLI" . 0.0)  ("DIMLWD" . -2)  ("DIMLWE" . -2)
                   ("DIMFXLON" . 0)  ("DIMTFILL" . 0))
        (sfs:setdim x))
      (foreach x vars (sfs:setdim x))
      (command "_.-DIMSTYLE" "_SAVE" name)
      (command "_.-DIMSTYLE" "_RESTORE" old)
      (foreach x sav (sfs:setdim x))))
  (if (tblsearch "DIMSTYLE" name) name (getvar "DIMSTYLE")))

(defun sfs:setup ()
  (foreach x *sfs-layers* (sfs:layer (car x) (cdr x)))
  (setq hid (sfs:ltype "HIDDEN" "Hidden __ __ __ __" '(0.25 -0.125) 37.5)
        dot (sfs:ltype "DOT"    "Dot . . . . . . ."  '(0.0 -0.25)   25.0)
        dt2 (sfs:ltype "DOT2"   "Dot (.5x) ........" '(0.0 -0.125)  12.5)
        st  (sfs:style "simplex")
        tb  (sfs:style "C1")
        d1  (sfs:dimstyle "7"
              (list (cons "DIMTXSTY" st) '("DIMBLK" . "_OBLIQUE")
                    '("DIMASZ" . 0.12) '("DIMEXO" . 0.06) '("DIMEXE" . 0.06)
                    '("DIMDLE" . 0.06) '("DIMTXT" . 0.3) '("DIMGAP" . 0.06)
                    '("DIMRND" . 0.1) '("DIMDEC" . 2) '("DIMTAD" . 2)
                    '("DIMTMOVE" . 2) '("DIMTIX" . 0) '("DIMTOFL" . 0)
                    '("DIMCLRD" . 2) '("DIMCLRE" . 2) '("DIMCLRT" . 7)))
        d2  (sfs:dimstyle "DIMDD"
              (list (cons "DIMTXSTY" tb) '("DIMBLK" . "_DOT")
                    '("DIMASZ" . 0.15) '("DIMEXO" . 0.0) '("DIMEXE" . 0.2)
                    '("DIMDLE" . 0.0) '("DIMTXT" . 0.5) '("DIMGAP" . 0.09)
                    '("DIMRND" . 0.0) '("DIMDEC" . 1) '("DIMTAD" . 1)
                    '("DIMTMOVE" . 1) '("DIMTIX" . 1) '("DIMTOFL" . 1)
                    '("DIMCLRD" . 0) '("DIMCLRE" . 0) '("DIMCLRT" . 4)))))

;; ===================================================================
;;  繪圖 : 座標以插入點為原點, 註記位移乘上 sc
;; ===================================================================

(defun sfs:make (l)
  (if (entmake l) (setq cnt (1+ cnt)) (setq bad (1+ bad))))

(defun sfs:pt (x y) (list (+ bx x) (+ by y) 0.0))

;; 圖元共同屬性. col = nil 隨圖層 ; lt = nil 或 (線型 . 比例)
;; 全部明確指定, 否則 entmake 會套用使用者目前的顏色, 線型, 線寬
(defun sfs:prop (lay col lt)
  (list (cons 8 lay)
        (cons 62 (if col col 256))
        (cons 6 (if lt (car lt) "BYLAYER"))
        (cons 48 (if lt (cdr lt) 1.0))
        '(370 . -1)))

(defun sfs:line (x1 y1 x2 y2 lay col lt)
  (sfs:make
    (append '((0 . "LINE")) (sfs:prop lay col lt)
            (list '(39 . 0.0) (cons 10 (sfs:pt x1 y1)) (cons 11 (sfs:pt x2 y2))))))

(defun sfs:poly (pts lay)
  (sfs:make
    (append '((0 . "LWPOLYLINE") (100 . "AcDbEntity")) (sfs:prop lay nil nil)
            (list '(100 . "AcDbPolyline") (cons 90 (length pts)) '(70 . 1))
            (mapcar '(lambda (p) (list 10 (+ bx (car p)) (+ by (cadr p)))) pts))))

;; just : 0 左中, 1 正中
(defun sfs:text (x y s h lay sty just)
  (sfs:make
    (append '((0 . "TEXT")) (sfs:prop lay nil nil)
            (list '(39 . 0.0) (cons 7 sty) (cons 1 s) (cons 40 h)
                  (cons 41 (cdr (assoc 41 (tblsearch "STYLE" sty))))
                  '(50 . 0.0) '(51 . 0.0) '(71 . 0) (cons 72 just) '(73 . 2)
                  (cons 10 (sfs:pt x y)) (cons 11 (sfs:pt x y))))))

;; 箭頭引線 + 文字, (x y) = 箭頭尖端
(defun sfs:tag (x y s / a b)
  (setq a (* 20.0 sc) b (* 4.0 sc))
  (sfs:make
    (append '((0 . "SOLID")) (sfs:prop "labels" nil nil)
            (list '(39 . 0.0) (cons 10 (sfs:pt x y))
                  (cons 11 (sfs:pt (+ x a) (+ y b)))
                  (cons 12 (sfs:pt (+ x a) (- y b)))
                  (cons 13 (sfs:pt (+ x a) (- y b))))))
  (sfs:line (+ x a) y (+ x (* 78.0 sc)) y "labels" nil nil)
  (sfs:text (+ x (* 86.0 sc)) y s th "bm" st 0))

;; 高程符號, (x y) = 三角形尖端
(defun sfs:level (x y s / a b)
  (setq a (* 12.0 sc) b (* 20.78 sc))
  (sfs:poly (list (list (- x a) (+ y b)) (list (+ x a) (+ y b)) (list x y)) "DIM")
  (sfs:text (+ x (* 16.0 sc)) (+ y (* 22.0 sc)) s th "bm" st 0))

;; 線性標註. ang = 0 水平, pi/2 垂直 ; tx = nil 時文字用預設位置
(defun sfs:dim (x1 y1 x2 y2 xd yd ang sty tx ty)
  (sfs:make
    (append '((0 . "DIMENSION") (100 . "AcDbEntity")) (sfs:prop "DIM" nil nil)
            (list '(100 . "AcDbDimension") (cons 10 (sfs:pt xd yd)))
            (if tx (list (cons 11 (sfs:pt tx ty))))
            (list (cons 70 (if tx 160 32)) '(1 . "") (cons 3 sty)
                  '(100 . "AcDbAlignedDimension")
                  (cons 13 (sfs:pt x1 y1)) (cons 14 (sfs:pt x2 y2))
                  (cons 50 ang) '(100 . "AcDbRotatedDimension")))))

;; 垂直標註. 間距太小時文字移到左側並上下錯開 dy
(defun sfs:vdim (x1 y1 x2 y2 xd dy / small)
  (setq small (< (abs (- y2 y1)) (* 60.0 sc)))
  (sfs:dim x1 y1 x2 y2 xd y2 (/ pi 2.0) d1
           (if small (- xd (* 40.0 sc)))
           (if small (+ (/ (+ y1 y2) 2.0) dy))))

;; 第 j 柱半寬, 以及梁線在端柱的止點 (強軸到翼鈑內側)
(defun sfs:half (j) (/ (if (nth j al) *sfe-ch* *sfe-cb*) 2.0))
(defun sfs:inner (j) (- (sfs:half j) (if (nth j al) *sfe-ct* 0.0)))

;; 第 j 柱頂高程 = 相鄰跨有梁的最高樓層之梁頂
(defun sfs:coltop (j / f top)
  (setq f 0)
  (foreach b bl
    (if (or (nth j b) (and (> j 0) (nth (1- j) b)))
      (setq top (- (nth f fe) (nth f ts))))
    (setq f (1+ f)))
  (if top top (- (last fe) (last ts))))

(defun sfs:drawcols (/ j w a in top pe e1 bot tw)
  (setq j 0 pe *sfe-pe* e1 *sfe-e1* w (/ *sfe-pw* 2.0) bot (- pe (* 220.0 sc))
        ;; 總長標註文字的半寬 (含間隙)
        tw (* 20.0 sc (1+ (strlen (sfs:num (last xs))))))
  (foreach x xs
    (setq a (sfs:half j) in (sfs:inner j) top (sfs:coltop j))
    ;; RC柱頭
    (sfs:line (- x w) pe (+ x w) pe "c3" nil nil)
    (sfs:line (- x w) pe (- x w) bot "c3" nil nil)
    (sfs:line (+ x w) pe (+ x w) bot "c3" nil nil)
    (sfs:tag (+ x w) (- pe (* 97.0 sc)) "RC柱頭")
    ;; 包覆至1F
    (if (and (nth j wl) (> e1 pe))
      (sfs:poly (list (list (- x w) pe) (list (+ x w) pe)
                      (list (+ x w) e1) (list (- x w) e1)) "c6"))
    ;; 鋼柱 : 強軸畫翼鈑厚, 弱軸畫中心虛線
    (sfs:line (- x a) pe (- x a) top "c7" nil nil)
    (sfs:line (+ x a) pe (+ x a) top "c7" nil nil)
    (sfs:line (- x a) top (+ x a) top "c7" nil nil)
    (if (nth j al)
      (if (< in a)
        (progn
          (sfs:line (- x in) pe (- x in) top "c7" nil nil)
          (sfs:line (+ x in) pe (+ x in) top "c7" nil nil)))
      (sfs:line x pe x top "beam" 2 hid))
    (if (/= *sfe-cm* ".")
      (sfs:tag (+ x a) (+ (max e1 pe) (* 134.0 sc)) *sfe-cm*))
    ;; 軸線
    (sfs:line x bot x (- yd (* 50.0 sc)) "GRID" nil dot)
    (if (and (> nb 1) (< (abs (- x (/ (last xs) 2.0))) tw))
      (progn                            ; 避開總長標註文字
        (sfs:line x yd x (+ yd (* 100.0 sc)) "SYM" nil nil)
        (sfs:line x (+ yd (* 168.0 sc)) x (+ yd (* 200.0 sc)) "SYM" nil nil))
      (sfs:line x yd x (+ yd (* 200.0 sc)) "SYM" nil nil))
    (sfs:make
      (append '((0 . "CIRCLE")) (sfs:prop "SYM" nil nil)
              (list '(39 . 0.0) (cons 10 (sfs:pt x (+ yd (* 300.0 sc))))
                    (cons 40 (* 100.0 sc)))))
    (sfs:text x (+ yd (* 300.0 sc)) (nth j gl) (* 80.0 sc) "SYM" tb 1)
    (setq j (1+ j))))

;; 斷面相同的連續跨畫成一條, 兩端止於端柱 ; 斷面改變處止於柱面
(defun sfs:drawbeams (/ f i e o q y1 y2 tf xl xr m)
  (setq f 0)
  (foreach b bl
    (setq y1 (- (nth f fe) (nth f ts)) i 0 f (1+ f))
    (while (< i nb)
      (if (setq o (nth i b))
        (progn
          (setq e (1+ i))
          (while (and (setq q (nth e b))
                      (equal (car q) (car o) 0.0001)
                      (equal (cadr q) (cadr o) 0.0001))
            (setq e (1+ e)))
          (setq xl (if (and (> i 0) (nth (1- i) b))
                     (+ (nth i xs) (sfs:half i))
                     (- (nth i xs) (sfs:inner i)))
                xr (if (nth e b)
                     (- (nth e xs) (sfs:half e))
                     (+ (nth e xs) (sfs:inner e)))
                y2 (- y1 (car o))
                tf (cadr o))
          (foreach y (if (> tf 0.0) (list y1 (- y1 tf) (+ y2 tf) y2) (list y1 y2))
            (sfs:line xl y xr y "beam" nil nil))
          (while (< i e)
            (setq m (caddr (nth i b)))
            (if (/= m ".")
              (sfs:text (+ (/ (+ (nth i xs) (nth (1+ i) xs)) 2.0)
                           (max (* 22.0 sc) (+ (/ *sfe-gw* 2.0) (* 12.0 sc))))
                        (- y2 (* 30.3 sc)) m th "bm" st 0))
            (setq i (1+ i))))
        (setq i (1+ i))))))

;; 間柱 : 位於跨中, 由柱底 (或下層梁頂) 畫到上層梁底 ; 梁內畫加勁板
(defun sfs:drawposts (/ i c w r f lv y0 y1 y2 o base)
  (setq i 0 w (/ *sfe-gw* 2.0) r (/ *sfs-rib* 2.0))
  (repeat nb
    (setq c    (/ (+ (nth i xs) (nth (1+ i) xs)) 2.0)
          i    (1+ i)
          f    0
          y0   ge
          lv   (max *sfe-e1* *sfe-pe* ge)
          base T)
    (foreach b bl
      (if (setq o (nth (1- i) b))
        (progn
          (setq y1 (- (nth f fe) (nth f ts)) y2 (- y1 (car o)))
          (if (and (member i (nth f pl)) (> y2 y0))
            (progn
              (if base (sfs:line (- c w) y0 (+ c w) y0 "c7" nil nil))
              (sfs:line (- c w) y0 (- c w) y2 "c7" nil nil)
              (sfs:line (+ c w) y0 (+ c w) y2 "c7" nil nil)
              (sfs:line c y0 c y2 "beam" 2 hid)
              (if (> r 0.0)
                (foreach x (list (- c r) (+ c r))
                  (sfs:line x (+ y2 (cadr o)) x (- y1 (cadr o)) "c6" nil nil)))
              (if (/= *sfe-gm* ".")
                (sfs:tag (+ c w)
                         (min (+ lv (* 134.0 sc)) (/ (+ y0 y2) 2.0))
                         *sfe-gm*))))
          (setq y0 y1 lv (nth f fe) base nil)))
      (setq f (1+ f)))))

;; 樓層線, 高程符號, 垂直標註 (左側), 跨距標註 (上方)
(defun sfs:drawdims (/ pe e1 sh lx sx xe x0 y0 i)
  (setq pe *sfe-pe* e1 *sfe-e1*
        ;; 柱頭或柱較寬, 高程字較長時整組左移
        sh (max 0.0 (- (/ *sfe-pw* 2.0) (* 40.0 sc)) (- (sfs:half 0) (* 20.0 sc)))
        sx (- sh)
        lx (- sx (* 28.0 sc (max 0 (- (strlen (sfs:sgn pe)) 3))))
        xe (+ (last xs) sh (* 274.0 sc)))
  ;; +0 , RC柱頭頂 , 1F
  (sfs:line (- lx (* 261.0 sc)) 0.0 xe 0.0 "c1" 4 dt2)
  (sfs:level (- lx (* 193.0 sc)) 0.0 "+0")
  (sfs:level (- lx (* 281.4 sc)) e1 "1F")
  (if (not (equal pe 0.0 0.001))
    (progn
      (sfs:line (- lx (* 261.0 sc)) pe xe pe "c1" 4 dt2)
      (sfs:level (- lx (* 136.2 sc)) pe (sfs:sgn pe))
      (sfs:vdim (- lx (* 90.6 sc)) 0.0 (- sx (* 40.0 sc)) pe (- lx (* 212.7 sc))
                (* sc (if (< pe 0.0) -25.6 25.6)))))
  (if (not (equal e1 0.0 0.001))
    (sfs:vdim (- lx (* 203.9 sc)) e1 (- lx (* 174.2 sc)) 0.0 (- lx (* 296.4 sc))
              (* sc (if (< e1 0.0) -14.5 14.5))))
  ;; 各樓層
  (setq x0 (- lx (* 239.0 sc)) y0 0.0 i 0)
  (foreach y fe
    (sfs:line (- sx (* 107.0 sc)) y xe y "c1" 4 dt2)
    (sfs:level (- lx (* 281.4 sc)) y (nth i *sfe-fn*))
    (sfs:vdim x0 y0 (- sx (* 85.0 sc)) y (- lx (* 391.4 sc)) 0.0)
    (if (> (nth i ts) 0.0)
      (sfs:vdim (- sx (* 26.5 sc)) y (- sx (* 26.5 sc)) (- y (nth i ts))
                (- sx (* 98.7 sc)) (* -17.7 sc)))
    (setq x0 (- sx (* 85.0 sc)) y0 y i (1+ i)))
  ;; 跨距
  (setq y0 (- yd (* 50.0 sc)))
  (mapcar '(lambda (a b) (sfs:dim a y0 b y0 b yd 0.0 d2 nil nil)) xs (cdr xs))
  (if (> nb 1)
    (sfs:dim 0.0 (+ yd (* 50.0 sc)) (last xs) (+ yd (* 50.0 sc))
             (last xs) (+ yd (* 100.0 sc)) 0.0 d2 nil nil)))

;; ===================================================================
;;  主程式
;; ===================================================================
(defun c:SFES (/ *error* ce grp chg sc th bx by yd p nb nf xs fe ts wl al gl bl
                 ge pl
                 hid dot dt2 st tb d1 d2 cnt bad)
  (setq ce (getvar "CMDECHO"))
  (defun *error* (msg)
    (setvar "CMDECHO" ce)
    ;; 畫到一半中斷時關閉復原群組 (2015 以後 *error* 內須改用 command-s)
    (if (and grp (= 8 (logand 8 (getvar "UNDOCTL"))))
      (if command-s
        (command-s "_.UNDO" "_END")
        (command "_.UNDO" "_END")))
    (princ (strcat "\nSFES 中止 : " msg))
    (princ))
  (princ "\n鋼構架立面圖 (有間柱)   單位 cm   (Enter = 採用 < > 內的值)")
  (sfs:input)
  (initget 1)
  (setq p  (trans (getpoint (strcat "\n指定插入點 (" (car gl) " 軸與 +0 線的交點): ")) 1 0)
        bx (car p)
        by (cadr p)
        sc (/ *sfs-scale* 100.0)
        th (* 40.0 sc)
        yd (+ (last fe) (* 189.0 sc))
        cnt 0
        bad 0
        ;; 需用指令建立標註型式時才開復原群組, 使一次 U 即可全部還原
        grp (and (= 1 (logand 3 (getvar "UNDOCTL")))
                 (not (and (tblsearch "DIMSTYLE" "7") (tblsearch "DIMSTYLE" "DIMDD")))))
  (if grp (command "_.UNDO" "_BEGIN"))
  (setvar "CMDECHO" 0)
  (sfs:setup)
  (sfs:drawdims)
  (sfs:drawcols)
  (sfs:drawbeams)
  (sfs:drawposts)
  (setvar "CMDECHO" ce)
  (if grp (command "_.UNDO" "_END"))
  (setq *sfe-ran* T)
  (princ (strcat "\n完成 : " (itoa nb) " 跨, " (itoa nf) " 層, 共 " (itoa cnt) " 個圖元."))
  (if (> bad 0) (princ (strcat "\n注意 : 有 " (itoa bad) " 個圖元無法建立.")))
  (princ))

(princ "\nSFE_SCA.lsp 已載入, 輸入 SFES 開始畫鋼構架立面圖 (有間柱).")
(princ)
