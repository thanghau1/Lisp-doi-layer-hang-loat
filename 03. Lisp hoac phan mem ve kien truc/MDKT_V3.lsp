;;; ===== helpers.lsp cua skill autocad-kien-truc (nhung san) =====
;;; Helper cho skill autocad-kien-truc. Nap 1 lan / phien AutoCAD bang system execute_lisp.
;;; Tat ca ham tra ve ename (hoac T) de goi tiep.
(vl-load-com)
(setq *kt-doc* (vla-get-ActiveDocument (vlax-get-acad-object)))
(setq *kt-ms* (vla-get-ModelSpace *kt-doc*))
(if (not *kt-k*) (setq *kt-k* 1.0))   ; he so ty le k = N/100
(if (not *kt-wall-sp*) (setq *kt-wall-sp* 31.25))  ; khoang cach net hatch tuong o 1:100

;; Dat ty le ban ve 1:N -> k, dim style A3-N. KHONG doi LTSCALE (doi se hong net tim cua ban ve dang co);
;; thay vao do tinh linetype scale cua duong tim: 5*N/LTSCALE  (1:100, LTSCALE=1 -> 500; LTSCALE=1000 -> 0.5)
(defun kt:scale (n / ds)
  (setq *kt-k* (/ n 100.0))
  (setq ds (strcat "A3-" (itoa n)))
  (if (tblsearch "DIMSTYLE" ds) (command "_.-DIMSTYLE" "_R" ds))
  (setq *kt-tim-lts* (/ (* 5.0 n) (getvar "LTSCALE")))
  (list n *kt-k* (getvar "DIMSTYLE") *kt-tim-lts*))

;; Chan ve nham ban ve (ZWCAD mo nhieu tab): (kt:guard "02. Ban ve.dwg") -> T neu dung ban ve, dang o Model
(defun kt:guard (name)
  (and (= (strcase (getvar "DWGNAME")) (strcase name)) (= (getvar "CTAB") "Model")))

(defun kt:pt (x y) (vlax-3d-point (list (float x) (float y) 0.0)))

;; Line
(defun kt:line (x1 y1 x2 y2 lay)
  (entmakex (list '(0 . "LINE") (cons 8 lay)
                  (list 10 (float x1) (float y1) 0.0) (list 11 (float x2) (float y2) 0.0))))

;; LWPolyline: pts = '((x y) ...), closed = T/nil
(defun kt:pl (pts closed lay)
  (entmakex (append (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 lay)
                          '(100 . "AcDbPolyline") (cons 90 (length pts)) (cons 70 (if closed 1 0)))
                    (mapcar '(lambda (p) (list 10 (float (car p)) (float (cadr p)))) pts))))

(defun kt:rect (x1 y1 x2 y2 lay)
  (kt:pl (list (list x1 y1) (list x2 y1) (list x2 y2) (list x1 y2)) T lay))

(defun kt:circle (cx cy r lay)
  (entmakex (list '(0 . "CIRCLE") (cons 8 lay) (list 10 (float cx) (float cy) 0.0) (cons 40 (float r)))))

;; Text: h = chieu cao THUC (da nhan k), just: 0 trai / 1 giua
(defun kt:text (x y s h sty lay / e)
  (setq e (vla-AddText *kt-ms* s (kt:pt x y) (float h)))
  (vla-put-StyleName e sty)
  (vla-put-Layer e lay)
  (vlax-vla-object->ename e))

;; Text canh giua tai (x,y), h tinh theo k: (kt:ctext x y "P.NGU" 220)
(defun kt:ctext (x y s hbase / e)
  (setq e (vla-AddText *kt-ms* s (kt:pt x y) (* hbase *kt-k*)))
  (vla-put-StyleName e "Thang - Tieu De")
  (vla-put-Layer e "G-Text")
  (vla-put-Alignment e acAlignmentMiddleCenter)
  (vla-put-TextAlignmentPoint e (kt:pt x y))
  (vlax-vla-object->ename e))

;; Chen block tren layer chi dinh. rot tinh bang DO.
(defun kt:ins (name x y sc rot lay / e)
  (setq e (vla-InsertBlock *kt-ms* (kt:pt x y) name (float sc) (float sc) (float sc) (* pi (/ rot 180.0))))
  (vla-put-Layer e lay)
  (vlax-vla-object->ename e))

;; Bounding box cua entity -> ((xmin ymin) (xmax ymax))
(defun kt:bbox (ent / mn mx)
  (vla-GetBoundingBox (vlax-ename->vla-object ent) 'mn 'mx)
  (setq mn (vlax-safearray->list mn) mx (vlax-safearray->list mx))
  (list (list (car mn) (cadr mn)) (list (car mx) (cadr mx))))

;; Chen block sao cho GOC DUOI-TRAI cua bbox nam tai (x,y) \U+2014 dung cho noi that (diem chen block khong o goc)
(defun kt:insll (name x y sc rot lay / e b)
  (setq e (kt:ins name x y sc rot lay) b (car (kt:bbox e)))
  (vla-Move (vlax-ename->vla-object e) (kt:pt (car b) (cadr b)) (kt:pt x y))
  e)

;; Chen block sao cho TAM bbox nam tai (x,y)
(defun kt:insc (name x y sc rot lay / e b)
  (setq e (kt:ins name x y sc rot lay) b (kt:bbox e))
  (vla-Move (vlax-ename->vla-object e)
            (kt:pt (/ (+ (caar b) (caadr b)) 2.0) (/ (+ (cadar b) (cadadr b)) 2.0)) (kt:pt x y))
  e)

;; Gan tham so block dong: (kt:dyn ent "Distance" 900.0)
(defun kt:dyn (ent prop val / o r)
  (setq o (vlax-ename->vla-object ent))
  (foreach d (vlax-invoke o 'GetDynamicBlockProperties)
    (if (= (strcase (vla-get-PropertyName d)) (strcase prop))
      (progn (vla-put-Value d (vlax-make-variant val)) (setq r T))))
  r)

;; Liet ke tham so dong cua 1 block
(defun kt:dynlist (ent)
  (mapcar '(lambda (d) (cons (vla-get-PropertyName d) (vlax-variant-value (vla-get-Value d))))
          (vlax-invoke (vlax-ename->vla-object ent) 'GetDynamicBlockProperties)))

;; Gan thuoc tinh: (kt:att ent "DIMENSION" "900x2200")
(defun kt:att (ent tag val / r)
  (foreach a (vlax-invoke (vlax-ename->vla-object ent) 'GetAttributes)
    (if (= (strcase (vla-get-TagString a)) (strcase tag)) (progn (vla-put-TextString a val) (setq r T))))
  r)

;; Hatch cho 1 bien kin (polyline dong). pat: "SOLID" "ANSI31" "AR-CONC" "EARTH"...
(defun kt:hatch (ent pat sc / h arr)
  (setq h (vla-AddHatch *kt-ms* acHatchPatternTypePreDefined pat :vlax-true))
  (setq arr (vlax-make-safearray vlax-vbObject '(0 . 0)))
  (vlax-safearray-put-element arr 0 (vlax-ename->vla-object ent))
  (vla-AppendOuterLoop h arr)
  (if (/= pat "SOLID") (vla-put-PatternScale h (float sc)))
  (vla-put-Layer h "G-Hatch")
  (vla-Evaluate h)
  (vlax-vla-object->ename h))

;; Tuong DON LE (khong giao tuong khac): hinh chu nhat dong kin, layer G-Cat, hatch ANSI31.
;; Neu tuong giao nhau -> KHONG dung ham nay (se khuyet goc L), dung kt:walls ben duoi.
(defun kt:wall (x1 y1 x2 y2 th hatch / a dx dy p)
  (setq a (atan (- y2 y1) (- x2 x1)) dx (* (/ th 2.0) (- (sin a))) dy (* (/ th 2.0) (cos a)))
  (setq p (kt:pl (list (list (+ x1 dx) (+ y1 dy)) (list (+ x2 dx) (+ y2 dy))
                       (list (- x2 dx) (- y2 dy)) (list (- x1 dx) (- y1 dy))) T "G-Cat"))
  (if hatch (kt:hfit (vlax-ename->vla-object (kt:hatch2 p nil "ANSI31" (* 250.0 *kt-k*))) (* *kt-wall-sp* *kt-k*)))
  p)

;; ---------- HE TUONG (giao nhau sach, khong khuyet goc) ----------
;; Khoang cach tu diem p den doan ab
(defun kt:segdist (p a b / dx dy l2 u q)
  (setq dx (- (car b) (car a)) dy (- (cadr b) (cadr a)) l2 (+ (* dx dx) (* dy dy)))
  (setq u (if (> l2 0) (/ (+ (* (- (car p) (car a)) dx) (* (- (cadr p) (cadr a)) dy)) l2) 0.0))
  (setq u (max 0.0 (min 1.0 u)) q (list (+ (car a) (* u dx)) (+ (cadr a) (* u dy))))
  (distance (list (car p) (cadr p)) q))

;; Noi cac doan thang (list (p1 p2)) thanh cac vong kin -> list cac list diem
(defun kt:chain (segs / loops s pts st en f)
  (while segs
    (setq s (car segs) segs (cdr segs) st (car s) en (cadr s) pts (list st en))
    (while (and (not (equal en st 0.5))
                (setq f (vl-some '(lambda (g) (if (or (equal (car g) en 0.5) (equal (cadr g) en 0.5)) g)) segs)))
      (setq segs (vl-remove f segs)
            en (if (equal (car f) en 0.5) (cadr f) (car f))
            pts (append pts (list en))))
    (if (equal en st 0.5) (setq pts (reverse (cdr (reverse pts)))))
    (setq loops (cons pts loops)))
  loops)

;; Bo dinh thang hang trong vong kin
(defun kt:simplify (pts / n i p0 p1 p2 r)
  (setq n (length pts) i 0)
  (repeat n
    (setq p0 (nth (rem (+ i n -1) n) pts) p1 (nth i pts) p2 (nth (rem (1+ i) n) pts))
    (if (> (abs (- (* (- (car p1) (car p0)) (- (cadr p2) (cadr p1)))
                   (* (- (cadr p1) (cadr p0)) (- (car p2) (car p1))))) 1.0)
      (setq r (cons p1 r)))
    (setq i (1+ i)))
  (reverse r))

;; Khoang cach net thuc te cua hatch (tu dxf 45/46); nil neu khong doc duoc
(defun kt:hspacing (e / d)
  (setq d (entget e))
  (if (assoc 45 d) (distance '(0.0 0.0) (list (cdr (assoc 45 d)) (cdr (assoc 46 d))))))

;; Chinh ty le hatch de khoang cach net = sp (mm). Khong phu thuoc file .pat he met hay he inch.
(defun kt:hfit (h sp / cur)
  (setq cur (kt:hspacing (vlax-vla-object->ename h)))
  (if (and cur (> cur 0.0))
    (progn (vla-put-PatternScale h (* (vla-get-PatternScale h) (/ sp cur))) (vla-Evaluate h))))

;; Hatch 1 vong ngoai + cac vong trong (lo)
(defun kt:hatch2 (outer inners pat sc / h)
  (setq h (vla-AddHatch *kt-ms* acHatchPatternTypePreDefined pat :vlax-true))
  (vlax-invoke h 'AppendOuterLoop (list (vlax-ename->vla-object outer)))
  (foreach i inners (vlax-invoke h 'AppendInnerLoop (list (vlax-ename->vla-object i))))
  (if (/= pat "SOLID") (vla-put-PatternScale h (float sc)))
  (vla-put-Layer h "G-Hatch")
  (vla-Evaluate h)
  (vlax-vla-object->ename h))

;; VE CA HE TUONG MOT LAN.
;;  ws   = list (x1 y1 x2 y2 th) theo TIM tuong; cho cua: tach thanh 2 doan (khong keo dai qua lo cua).
;;  cols = list ename duong bao cot (G-Betong) de tru ra khoi tuong, hoac nil.
;;  hatch = T -> hatch ANSI31 tren G-Hatch, khoang cach net = *kt-wall-sp* x k (31.25 mm o 1:100 nhu MB hien co).
;; Dau tuong cham vao tuong khac (goc L, chu T) duoc keo dai them th_khac/2 -> giao vuong goc, khong khuyet goc.
;; Ket qua: polyline kin layer G-Cat (moi khoi tuong 1 vong), tra ve list ename.
(defun kt:walls (ws cols hatch / rs w a b u ea eb dx dy ang p tmp reg objs lines todo o segs loops pls info outs ins bb)
  (foreach w ws
    (setq a (list (float (nth 0 w)) (float (nth 1 w))) b (list (float (nth 2 w)) (float (nth 3 w)))
          ang (angle a b) ea 0.0 eb 0.0)
    (foreach v ws
      (if (not (eq v w))
        (progn
          (if (< (kt:segdist a (list (nth 0 v) (nth 1 v)) (list (nth 2 v) (nth 3 v))) 1.0) (setq ea (max ea (/ (nth 4 v) 2.0))))
          (if (< (kt:segdist b (list (nth 0 v) (nth 1 v)) (list (nth 2 v) (nth 3 v))) 1.0) (setq eb (max eb (/ (nth 4 v) 2.0)))))))
    (setq a (polar a (+ ang pi) ea) b (polar b ang eb)
          dx (* (/ (nth 4 w) 2.0) (- (sin ang))) dy (* (/ (nth 4 w) 2.0) (cos ang)))
    (setq tmp (kt:pl (list (list (+ (car a) dx) (+ (cadr a) dy)) (list (+ (car b) dx) (+ (cadr b) dy))
                           (list (- (car b) dx) (- (cadr b) dy)) (list (- (car a) dx) (- (cadr a) dy))) T "G-Cat"))
    (setq rs (append rs (vlax-invoke *kt-ms* 'AddRegion (list (vlax-ename->vla-object tmp)))))
    (entdel tmp))
  (setq reg (car rs))
  (foreach r (cdr rs) (vla-Boolean reg acUnion r))
  (foreach c cols
    (foreach cr (vlax-invoke *kt-ms* 'AddRegion (list (vlax-ename->vla-object c)))
      (vla-Boolean reg acSubtraction cr)))
  ;; explode den khi chi con LINE
  (setq todo (list reg))
  (while todo
    (setq o (car todo) todo (cdr todo) objs (vlax-invoke o 'Explode))
    (vla-Delete o)
    (foreach x objs
      (if (= (vla-get-ObjectName x) "AcDbRegion") (setq todo (cons x todo)) (setq lines (cons x lines)))))
  (foreach l lines
    (setq segs (cons (list (list (car (vlax-get l 'StartPoint)) (cadr (vlax-get l 'StartPoint)))
                           (list (car (vlax-get l 'EndPoint)) (cadr (vlax-get l 'EndPoint)))) segs))
    (vla-Delete l))
  (foreach lp (kt:chain segs)
    (setq pls (cons (kt:pl (kt:simplify lp) T "G-Cat") pls)))
  ;; hatch: vong nam BEN TRONG vong khac (diem-trong-da-giac) = lo
  (if hatch
    (progn
      (setq info (mapcar '(lambda (e) (cons e (kt:plpts e))) pls))
      (foreach i info
        (if (not (vl-some '(lambda (j) (and (not (eq (car i) (car j))) (kt:inpoly (cadr i) (cdr j)))) info))
          (progn
            (setq ins nil)
            (foreach j info
              (if (and (not (eq (car i) (car j))) (kt:inpoly (cadr j) (cdr i)))
                (setq ins (cons (car j) ins))))
            (kt:hfit (vlax-ename->vla-object (kt:hatch2 (car i) ins "ANSI31" (* 250.0 *kt-k*))) (* *kt-wall-sp* *kt-k*)))))))
  pls)

;; Dinh cua LWPOLYLINE -> list (x y)
(defun kt:plpts (e)
  (mapcar '(lambda (x) (list (cadr x) (caddr x))) (vl-remove-if-not '(lambda (x) (= (car x) 10)) (entget e))))

;; Diem p nam trong da giac pts (ray casting)
(defun kt:inpoly (p pts / n i j a b in)
  (setq n (length pts) i 0 j (1- n) in nil)
  (while (< i n)
    (setq a (nth i pts) b (nth j pts))
    (if (and (/= (> (cadr a) (cadr p)) (> (cadr b) (cadr p)))
             (< (car p) (+ (car a) (/ (* (- (car b) (car a)) (- (cadr p) (cadr a))) (- (cadr b) (cadr a))))))
      (setq in (not in)))
    (setq j i i (1+ i)))
  in)

;; Cot chu nhat tam (cx,cy) b x h, G-Betong + SOLID
(defun kt:col (cx cy b h / p)
  (setq p (kt:rect (- cx (/ b 2.0)) (- cy (/ h 2.0)) (+ cx (/ b 2.0)) (+ cy (/ h 2.0)) "G-Betong"))
  (kt:hatch p "SOLID" 1.0)
  p)

;; Truc: duong G-Tim tu (x1,y1)->(x2,y2) + bubble 'ky hieu truc' o dau (x1,y1), lui ra ngoai 1 khoang theo huong truc
;; ---------- TRUC ----------
;; Duong tim G-Tim; bong "ky hieu truc" o CA HAI DAU. Block goc phi 689 o scale 1.
;; Scale bong = *kt-bub-factor* x k ; tam bong cach dau duong tim dung bang ban kinh (344.5 x scale).
;; Layer bong = *kt-bub-lay*. Mac dinh theo du an NVH (SKILL muc 0B): 1.5 tren G-Thay; du an khac thi doi 2 bien sau khi nap.
;; Linetype scale duong tim = *kt-tim-lts* (kt:scale tinh theo LTSCALE hien hanh).
(setq *kt-bub-factor* 1.5)
(setq *kt-bub-lay* "G-Thay")
(if (not *kt-tim-lts*) (setq *kt-tim-lts* (/ (* 500.0 *kt-k*) (getvar "LTSCALE"))))
(defun kt:axis (x1 y1 x2 y2 label / a l d e1 e2 sc off)
  (setq l (kt:line x1 y1 x2 y2 "G-Tim") d (entget l))
  (entmod (append d (list (cons 48 *kt-tim-lts*))))
  (setq a (atan (- y1 y2) (- x1 x2)) sc (* *kt-bub-factor* *kt-k*) off (* 344.5 sc))
  (setq e1 (kt:ins "ky hieu truc" (+ x1 (* off (cos a))) (+ y1 (* off (sin a))) sc 0 *kt-bub-lay*))
  (setq e2 (kt:ins "ky hieu truc" (- x2 (* off (cos a))) (- y2 (* off (sin a))) sc 0 *kt-bub-lay*))
  (kt:att e1 "1" label) (kt:att e2 "1" label)
  (list l e1 e2))

;; ---------- TEN PHONG + DIEN TICH (theo ban mau) ----------
;; Ten phong + dien tich, can giua, style "Thang - Tieu De", G-Text. (x,y) = tam nhan; dt = m2 (thong thuy).
;; Mac dinh theo MB dang co (1:100): ten 220, dien tich 176, tien to "S=". Nha pho 1:50: dat 132 / 100 / "DT ".
(defun kt:tc (x y s h / o)
  (setq o (vla-AddText *kt-ms* s (kt:pt x y) (float h)))
  (vla-put-StyleName o "Thang - Tieu De") (vla-put-Layer o "G-Text")
  (vla-put-Alignment o acAlignmentCenter) (vla-put-TextAlignmentPoint o (kt:pt x y))
  (vlax-vla-object->ename o))
(if (not *kt-room-prefix*) (setq *kt-room-prefix* "S="))
(defun kt:room (x y name dt / h1 h2)
  (setq h1 (if *kt-room-h1* *kt-room-h1* (* 220.0 *kt-k*)) h2 (if *kt-room-h2* *kt-room-h2* (* 176.0 *kt-k*)))
  (list (kt:tc x (+ y (* 0.3 h1)) name h1)
        (kt:tc x (- y (* 0.1 h1) h2) (strcat *kt-room-prefix* (rtos dt 2 1) "M2") h2)))

;; ---------- SO BAC CAU THANG (theo ban mau) ----------
;; Ghi so thu tu tung bac, chu h100 can giua tai tam bac. x = truc ghi so (lech ~110 canh mui ten di len),
;; y0 = tam bac dau tien, step = +-be rong bac (250), n = so bac, start = so dau tien.
(defun kt:stairodd (x y0 step / k r)
  ;; so bac le 1,3,5,7,9 (ket thuc tai 9); step = khoang cach giua 2 so
  (setq k 0)
  (foreach n '(1 3 5 7 9) (setq r (cons (kt:tc x (- (+ y0 (* k step)) 50) (itoa n) 100) r) k (1+ k)))
  r)
;; So bac le 1,3,5,... den n bac (vd 21 bac -> 1..21). step = khoang cach giua 2 so (= 2 x be rong mat bac, co dau theo chieu di len)
(defun kt:stairodd2 (x y0 step n / k v r)
  (setq k 0 v 1)
  (while (<= v n)
    (setq r (cons (kt:tc x (- (+ y0 (* k step)) 50) (itoa v) 100) r) k (1+ k) v (+ v 2)))
  r)
(defun kt:stairnum (x y0 step n start / i r)
  (setq i 0)
  (repeat n (setq r (cons (kt:tc x (- (+ y0 (* i step)) 50) (itoa (+ start i)) 100) r) i (1+ i)))
  r)

;; Kich thuoc thang/ngang: dim tu p1->p2, duong dim di qua (dx,dy). horiz T = ngang, nil = doc, :aligned = theo canh
(defun kt:dim (x1 y1 x2 y2 dx dy mode / d)
  (setq d (if (= mode :aligned)
            (vla-AddDimAligned *kt-ms* (kt:pt x1 y1) (kt:pt x2 y2) (kt:pt dx dy))
            (vla-AddDimRotated *kt-ms* (kt:pt x1 y1) (kt:pt x2 y2) (kt:pt dx dy) (if mode 0.0 (/ pi 2.0)))))
  (vla-put-StyleName d (getvar "DIMSTYLE"))
  (vla-put-Layer d "G-Dim")
  ;; NVH: DIMFXLON=0, cat chan bang kt:cutdim. Dat *kt-dimfxl* (vd 500.0) neu du an dung chan co dinh.
  (if *kt-dimfxl* (progn (vla-put-ExtLineFixedLenSuppress d :vlax-true) (vla-put-ExtLineFixedLen d *kt-dimfxl*)))
  (vlax-vla-object->ename d))
(setq *kt-dimfxl* nil)

;; Chuoi kich thuoc: xs = '(x0 x1 x2 ...) tren cung y, dim ngang tai yd
(defun kt:dimchainx (xs y yd / r)
  (while (cadr xs) (setq r (cons (kt:dim (car xs) y (cadr xs) y (car xs) yd T) r)) (setq xs (cdr xs))) r)
(defun kt:dimchainy (ys x xd / r)
  (while (cadr ys) (setq r (cons (kt:dim x (car ys) x (cadr ys) xd (car ys) nil) r)) (setq ys (cdr ys))) r)

;; ---------- CAT CHAN DIM (thuat toan lenh CD2 trong CUTDIM.lsp, khong tuong tac) ----------
;; ents = list ename DIMENSION (cung 1 phia), pt = (x y) 1 diem tren duong "cat": moi chan dim (dxf 13/14)
;; duoc doi ve giao diem cua duong qua pt song song duong dim. Vi tri duong cat lay theo SKILL muc 3 / quy uoc cua du an.
(defun kt:cutdim (ents pt / n ds p10 p13 p14 gy gx pti)
  (setq pt (list (float (car pt)) (float (cadr pt)) 0.0) n 0)
  (foreach e ents
    (setq ds (entget e))
    (if (and (= (cdr (assoc 0 ds)) "DIMENSION") (member (cdr (assoc 70 ds)) '(0 32 33 160 161)))
      (progn
        (setq p10 (cdr (assoc 10 ds)) p13 (cdr (assoc 13 ds)) p14 (cdr (assoc 14 ds))
              gy (angle p10 p14) gx (+ gy (/ pi 2)) pti (polar pt gx 2))
        (setq ds (subst (cons 13 (inters pt pti p13 (polar p13 gy 2) nil)) (assoc 13 ds) ds))
        (setq ds (subst (cons 14 (inters pt pti p14 (polar p14 gy 2) nil)) (assoc 14 ds) ds))
        (entmod ds) (setq n (1+ n)))))
  n)

;; ---------- CAO DO ----------
;; Block Coskhac, thuoc tinh that la "+24.000" (KHONG phai "+22.00"). val vd "-0.150" "+0.000" "+0.000"
; scale cao do = 1.1 x k (ban mau: 1.1 o 1:100, 0.55 o 1:50). Dat *kt-cos-sc* de ep gia tri khac.
(defun kt:cos (x y val / e)
  (setq e (kt:ins "Coskhac" x y (if *kt-cos-sc* *kt-cos-sc* (* 1.1 *kt-k*)) 0 "G-Others"))
  (if (not (kt:att e "+24.000" val))
    (foreach a (vlax-invoke (vlax-ename->vla-object e) 'GetAttributes) (vla-put-TextString a val)))
  e)

(princ "kt helpers loaded")

;;; ===== het helpers.lsp =====
;;; =====================================================================
;;; MDKT - VE MAT DUNG TU MAT BANG (khong can SketchUp)
;;; Quy trinh: quet mat bang tung tang -> nhan dien tuong, o cua, phan dua ra ->
;;; HOI cao do tang, chieu cao cua, bo cua so, lan can, mai, phao... (moi muc co gia tri de xuat, tron 10 mm)
;;; -> ve mat dung theo canh nha da chon. Ve xong ban tu sua chi tiet; sau do dung MCKT ve mat cat.
;;; Cach dung:
;;;   1. Mo ban ve co mat bang cong nang (co block mau cao do "Coskhac", "ky hieu truc", "KHUNG LAM VIEC",
;;;      dim style A3-N, layer G-*).
;;;   2. Nap file nay (APPLOAD hoac keo tha). helpers da nhung san o dau file.
;;;   3. Go lenh MDKT va tra loi cac cau hoi (Enter = nhan gia tri de xuat).
;;; Log: MDKT.log (canh file DWG). Du lieu cho MCKT: MDKT_du_lieu.lsp (canh file DWG).
;;; =====================================================================
(vl-load-com)
(setq *md-ox* 0.0 *md-oy* 0.0 *md-k* 0.6 *md-n* 60 *md-dli* 300.0 *md-cs* -450.0 *md-cos* nil *md-lf* nil)
(setq *md-lays* '("G-CAT" "G-BETONG" "G-CUA" "G-KINH" "G-THAY" "G-MANH" "G-TUONG"))
(setq *md-I* '(1.0 0.0 0.0 1.0 0.0 0.0))

(defun md:log (s) (princ (strcat "\n" s)) (if *md-lf* (write-line s *md-lf*)) s)
(defun md:X (x) (+ (float x) *md-ox*))
(defun md:Y (y) (+ (float y) *md-oy*))
(defun md:r10 (v) (if (>= v 0) (* 10 (fix (+ (/ v 10.0) 0.5))) (- (* 10 (fix (+ (/ (- v) 10.0) 0.5))))))
(defun md:fmt (v) (rtos v 2 0))
(defun md:mm->lvl (v) (cond ((= v 0) "%%P0.000") ((> v 0) (strcat "+" (rtos (/ v 1000.0) 2 3))) (T (rtos (/ v 1000.0) 2 3))))

(defun md:nums (s / out tok i c)
  (setq out nil tok "" i 1)
  (while (<= i (strlen s))
    (setq c (substr s i 1))
    (if (member c '(" " "," ";"))
      (progn (if (/= tok "") (setq out (cons (atof tok) out))) (setq tok ""))
      (setq tok (strcat tok c)))
    (setq i (1+ i)))
  (if (/= tok "") (setq out (cons (atof tok) out)))
  (reverse out))
(defun md:numstr (l / s) (setq s "") (foreach v l (setq s (strcat s (if (= s "") "" " ") (rtos v 2 0)))) s)
(defun md:uniq (l / out) (foreach v l (if (not (vl-position v out)) (setq out (cons v out)))) (reverse out))
(defun md:ask-num (msg def / r) (setq r (getreal (strcat "\n" msg " <" (rtos def 2 0) ">: "))) (if r r def))
(defun md:ask-r10 (msg def) (md:r10 (md:ask-num msg def)))
(defun md:ask-str (msg def / r) (setq r (getstring T (strcat "\n" msg " <" def ">: "))) (if (= r "") def r))
(defun md:subst-nth (n v l / i out)
  (setq i 0)
  (foreach x l (setq out (cons (if (= i n) v x) out) i (1+ i)))
  (reverse out))

;; ---------------------------------------------------------------- doc mat bang (ke ca block long nhau)
;; M = ma tran affine (a b c d e f): x' = a*x + c*y + e ; y' = b*x + d*y + f
(defun md:mmul (P Q)
  (list (+ (* (nth 0 P) (nth 0 Q)) (* (nth 2 P) (nth 1 Q)))
        (+ (* (nth 1 P) (nth 0 Q)) (* (nth 3 P) (nth 1 Q)))
        (+ (* (nth 0 P) (nth 2 Q)) (* (nth 2 P) (nth 3 Q)))
        (+ (* (nth 1 P) (nth 2 Q)) (* (nth 3 P) (nth 3 Q)))
        (+ (* (nth 0 P) (nth 4 Q)) (* (nth 2 P) (nth 5 Q)) (nth 4 P))
        (+ (* (nth 1 P) (nth 4 Q)) (* (nth 3 P) (nth 5 Q)) (nth 5 P))))
(defun md:ap (M p)
  (list (+ (* (nth 0 M) (car p)) (* (nth 2 M) (cadr p)) (nth 4 M))
        (+ (* (nth 1 M) (car p)) (* (nth 3 M) (cadr p)) (nth 5 M))))
(defun md:minsert (ed bp / ip sx sy ang a b c d)
  (setq ip (cdr (assoc 10 ed))
        sx (if (assoc 41 ed) (cdr (assoc 41 ed)) 1.0)
        sy (if (assoc 42 ed) (cdr (assoc 42 ed)) 1.0)
        ang (if (assoc 50 ed) (cdr (assoc 50 ed)) 0.0))
  (setq a (* sx (cos ang)) b (* sx (sin ang)) c (- (* sy (sin ang))) d (* sy (cos ang)))
  (list a b c d
        (- (car ip) (+ (* a (car bp)) (* c (cadr bp))))
        (- (cadr ip) (+ (* b (car bp)) (* d (cadr bp))))))

(defun md:addseg (lay p q M / a b)
  (if (member (strcase lay) *md-lays*)
    (progn
      (setq a (md:ap M p) b (md:ap M q))
      (setq *md-seg* (cons (list (strcase lay) (car a) (cadr a) (car b) (cadr b)) *md-seg*)))))

;; thu thap doan thang cua 1 doi tuong (de quy vao block). play = layer cua INSERT cha (cho entity tren layer 0)
(defun md:coll (e M depth play / ed typ lay pts n i cl nm bp M2 en cen r a0 a1)
  (setq ed (entget e) typ (cdr (assoc 0 ed)) lay (cdr (assoc 8 ed)))
  (if (and (= lay "0") play) (setq lay play))
  (cond
    ((= typ "LINE") (md:addseg lay (cdr (assoc 10 ed)) (cdr (assoc 11 ed)) M))
    ((= typ "ARC")
     (setq cen (cdr (assoc 10 ed)) r (cdr (assoc 40 ed)) a0 (cdr (assoc 50 ed)) a1 (cdr (assoc 51 ed)))
     (md:addseg lay (list (+ (car cen) (* r (cos a0))) (+ (cadr cen) (* r (sin a0))))
                    (list (+ (car cen) (* r (cos a1))) (+ (cadr cen) (* r (sin a1)))) M))
    ((= typ "LWPOLYLINE")
     (setq pts (mapcar 'cdr (vl-remove-if-not '(lambda (x) (= (car x) 10)) ed))
           n (length pts) cl (= 1 (logand 1 (cdr (assoc 70 ed)))) i 0)
     (while (< i (1- n))
       (md:addseg lay (nth i pts) (nth (1+ i) pts) M)
       (setq i (1+ i)))
     (if (and cl (> n 2)) (md:addseg lay (nth (1- n) pts) (car pts) M)))
    ((and (= typ "INSERT") (< depth 5))
     (setq nm (cdr (assoc 2 ed)))
     (if (and (tblsearch "BLOCK" nm) (tblobjname "BLOCK" nm))
       (progn
         (setq bp (cdr (assoc 10 (tblsearch "BLOCK" nm))))
         (if (not bp) (setq bp (list 0.0 0.0 0.0)))
         (setq M2 (md:mmul M (md:minsert ed bp)))
         (setq en (entnext (tblobjname "BLOCK" nm)))
         (while (and en (/= (cdr (assoc 0 (entget en))) "ENDBLK"))
           (md:coll en M2 (1+ depth) lay)
           (setq en (entnext en)))))))
  T)

;; khung toa do cua canh nha: goc p1, truc u theo p1->p2, v huong RA NGOAI (nguoi nhin dung ngoai nha, p1 ben trai)
(defun md:U (x y) (+ (* (- x *md-x0*) *md-ex*) (* (- y *md-y0*) *md-ey*)))
(defun md:V (x y) (+ (* (- x *md-x0*) *md-ey*) (* (- y *md-y0*) (- *md-ex*))))
(defun md:seg->loc (s)
  (list (nth 0 s) (md:U (nth 1 s) (nth 2 s)) (md:V (nth 1 s) (nth 2 s)) (md:U (nth 3 s) (nth 4 s)) (md:V (nth 3 s) (nth 4 s))))

;; ---------------------------------------------------------------- phan tich canh nha
;; par = ((lay umin umax v) ...) cac doan song song voi canh nha
(defun md:groups (par L lays vlo vhi / sel cur out lastv)
  (setq sel (vl-remove-if-not
              '(lambda (p) (and (member (car p) lays) (>= (nth 3 p) vlo) (<= (nth 3 p) vhi)
                                (> (nth 2 p) -50.0) (< (nth 1 p) (+ L 50.0))))
              par))
  (setq sel (vl-sort sel '(lambda (a b) (< (nth 3 a) (nth 3 b)))))
  (foreach p sel
    (if (and cur (<= (- (nth 3 p) lastv) 250.0))
      (setq cur (cons p cur))
      (progn (if cur (setq out (cons (reverse cur) out))) (setq cur (list p))))
    (setq lastv (nth 3 p)))
  (if cur (setq out (cons (reverse cur) out)))
  (reverse out))

;; thong tin nhom: (vface umin umax tong-dai items)
;; vface = v lon nhat trong cac "thung v" (10 mm) cua tuong (G-Cat/G-Betong) co tong dai >= 400; bo qua net be/lech
(defun md:ginfo (g L / bins vb vf a b tot e)
  (foreach p g
    (if (member (car p) '("G-CAT" "G-BETONG"))
      (progn
        (setq vb (md:r10 (nth 3 p)))
        (if (assoc vb bins)
          (setq bins (subst (cons vb (+ (cdr (assoc vb bins)) (- (nth 2 p) (nth 1 p)))) (assoc vb bins) bins))
          (setq bins (cons (cons vb (- (nth 2 p) (nth 1 p))) bins))))))
  (setq vf nil)
  (foreach x bins (if (>= (cdr x) 400.0) (setq vf (if vf (max vf (car x)) (car x)))))
  (if (not vf) (foreach p g (setq vf (if vf (max vf (nth 3 p)) (nth 3 p)))))
  (setq a 1e9 b -1e9 tot 0.0)
  (foreach p g
    (if (>= (nth 3 p) (- vf 120.0))
      (setq a (min a (nth 1 p)) b (max b (nth 2 p))
            tot (+ tot (max 0.0 (- (min L (nth 2 p)) (max 0.0 (nth 1 p))))))))
  (list vf (max 0.0 a) (min (float L) b) tot g))

(defun md:cover (items lays u1 u2 / iv out cur)
  (foreach p items
    (if (member (car p) lays)
      (setq iv (cons (list (max u1 (nth 1 p)) (min u2 (nth 2 p))) iv))))
  (setq iv (vl-remove-if '(lambda (x) (>= (car x) (cadr x))) iv))
  (setq iv (vl-sort iv '(lambda (a b) (< (car a) (car b)))))
  (foreach x iv
    (if (and cur (<= (car x) (+ (cadr cur) 5.0)))
      (setq cur (list (car cur) (max (cadr cur) (cadr x))))
      (progn (if cur (setq out (cons cur out))) (setq cur x))))
  (if cur (setq out (cons cur out)))
  (reverse out))

(defun md:gaps (iv u1 u2 minw / cur out)
  (setq cur u1)
  (foreach x iv
    (if (> (- (car x) cur) minw) (setq out (cons (list cur (car x)) out)))
    (setq cur (max cur (cadr x))))
  (if (> (- u2 cur) minw) (setq out (cons (list cur u2) out)))
  (reverse out))

;; phan cua [u1,u2] khong nam trong cac doan cuts
(defun md:subtract (u1 u2 cuts / cur out)
  (setq cur u1)
  (foreach c (vl-sort cuts '(lambda (a b) (< (car a) (car b))))
    (if (> (car c) cur) (setq out (cons (list cur (min u2 (car c))) out)))
    (setq cur (max cur (cadr c))))
  (if (< cur u2) (setq out (cons (list cur u2) out)))
  (reverse out))

;; phan loai khoang trong (u1,u2) tai mat phang v = vref dua tren net ben trong
(defun md:inrange (s u1 u2 vref)
  (and (>= (min (nth 1 s) (nth 3 s)) (- u1 30.0)) (<= (max (nth 1 s) (nth 3 s)) (+ u2 30.0))
       (>= (min (nth 2 s) (nth 4 s)) (- vref 400.0)) (<= (max (nth 2 s) (nth 4 s)) (+ vref 800.0))))
(defun md:hcover (loc u1 u2 vref lay / iv cov tot)
  (foreach s loc
    (if (and (= (car s) lay) (< (abs (- (nth 2 s) (nth 4 s))) 3.0)
             (>= (min (nth 1 s) (nth 3 s)) (- u1 30.0)) (<= (max (nth 1 s) (nth 3 s)) (+ u2 30.0))
             (< (abs (- (/ (+ (nth 2 s) (nth 4 s)) 2.0) vref)) 160.0))
      (setq iv (cons (list (car s) (min (nth 1 s) (nth 3 s)) (max (nth 1 s) (nth 3 s)) 0.0) iv))))
  (setq cov (md:cover iv (list lay) u1 u2) tot 0.0)
  (foreach x cov (setq tot (+ tot (- (cadr x) (car x)))))
  (/ tot (max 1.0 (- u2 u1))))
(defun md:classify (loc u1 u2 vref kflag / hk hc ht)
  (if (and (>= (md:hcover loc u1 u2 vref "G-CUA") 0.5) (not (vl-some '(lambda (s) (and (= (car s) "G-KINH") (md:inrange s u1 u2 vref))) loc)))
    "H"
    (md:classify2 loc u1 u2 vref kflag)))
(defun md:classify2 (loc u1 u2 vref kflag / hk hc ht)
  (foreach s loc
    (if (md:inrange s u1 u2 vref)
      (cond ((= (car s) "G-KINH") (setq hk T))
            ((= (car s) "G-CUA") (setq hc T))
            ((= (car s) "G-THAY") (setq ht T)))))
  (cond (hk "S")
        (hc "D")
        (kflag "L")
        (ht "S")
        ((>= (- u2 u1) 1200.0) "D")
        (T "S")))

;; quet 1 tang -> (k mainv mainitems cands loc depth)  ; cands = ((vface umin umax items kind) ...)
(defun md:scan-floor (k / ss p1 p2 d i loc par groups infos best mainv mainit cands mg bd g vf mi ax)
  (setq ss (progn (princ (if (> k *md-nf*) "\nMAT BANG MAI (Enter = khong co): " (strcat "\nTANG " (itoa k) ": chon (window) toan bo mat bang tang nay: "))) (ssget '((0 . "LINE,LWPOLYLINE,ARC,INSERT")))))
  (if (and (not ss) (> k *md-nf*)) (setq ss 'none))
  (if (not ss) (progn (princ "\nHuy.") (exit)))
  (if (eq ss 'none) (setq p1 'none) (setq p1 (getpoint (strcat "\nTang " (itoa k) ": pick goc TRAI mat nha (dung ngoai nha nhin vao; nen bat diem goc cot, cung vi tri o moi tang): "))))
  (if (eq p1 'none) nil (md:scan-floor2 k ss p1)))
(defun md:scan-floor2 (k ss p1 / p2 d i loc par groups infos best mainv mainit cands mg bd g vf mi ax)
  (if (not p1) (progn (princ "\nHuy.") (exit)))
  (setq p2 (getpoint p1 "\nPick goc PHAI mat nha: "))
  (if (not p2) (progn (princ "\nHuy.") (exit)))
  (setq d (distance (list (car p1) (cadr p1)) (list (car p2) (cadr p2))))
  (setq *md-x0* (car p1) *md-y0* (cadr p1) *md-ex* (/ (- (car p2) (car p1)) d) *md-ey* (/ (- (cadr p2) (cadr p1)) d))
  (if (= k 1) (progn (setq *md-L* d) (setq *md-axes* (md:find-axes ss p1 p2)))
    (if (> (abs (- d *md-L*)) 30.0)
      (md:log (strcat "!! Tang " (itoa k) ": chieu dai mat nha " (md:fmt d) " khac tang 1 (" (md:fmt *md-L*) ") - kiem tra lai 2 diem pick"))))
  (setq *md-seg* nil)
  (repeat (setq i (sslength ss)) (md:coll (ssname ss (setq i (1- i))) *md-I* 0 nil))
  (setq loc (mapcar 'md:seg->loc *md-seg*))
  (md:log (strcat "Tang " (itoa k) ": doc duoc " (itoa (length loc)) " doan net, mat nha dai " (md:fmt d) " mm"))
  (foreach s loc
    (if (and (< (abs (- (nth 2 s) (nth 4 s))) 3.0) (>= (abs (- (nth 1 s) (nth 3 s))) 100.0))
      (setq par (cons (list (car s) (min (nth 1 s) (nth 3 s)) (max (nth 1 s) (nth 3 s)) (/ (+ (nth 2 s) (nth 4 s)) 2.0)) par))))
  ;; nhom mat phang tuong (G-Cat, G-Betong, G-Thay) trong dai v = -350..4000
  (setq groups (md:groups par d '("G-CAT" "G-BETONG" "G-THAY" "G-CUA") -350.0 4000.0))
  (foreach g groups
    (setq mi (md:ginfo g d))
    (if (>= (nth 3 mi) 300.0) (setq infos (cons mi infos))))
  (setq infos (reverse infos) bd 1e9)
  (foreach mi infos (if (< (abs (car mi)) bd) (setq bd (abs (car mi)) best mi)))
  (if (and best (<= bd 500.0)) (setq mainv (car best) mainit (nth 4 best)) (setq mainv 0.0 mainit nil best nil))
  (foreach mi infos
    (if (and (not (eq mi best)) (> (car mi) (+ mainv 60.0)))
      (setq cands (cons (list (car mi) (nth 1 mi) (nth 2 mi) (nth 4 mi) "W") cands))))
  ;; tang 1: nhom th\U+1EC1m/bac (G-Manh) phia ngoai
  (if (= k 1)
    (progn
      (setq par (vl-remove-if-not '(lambda (p) (and (= (car p) "G-MANH") (> (nth 3 p) (+ mainv 60.0)) (<= (nth 3 p) 4000.0))) par))
      (if par
        (progn
          (setq mi (md:ginfo par d))
          (if (>= (nth 3 mi) 300.0)
            (setq cands (cons (list (car mi) (nth 1 mi) (nth 2 mi) (nth 4 mi) "M") cands)))))))
  (setq bd 0.0)
  (foreach s loc
    (if (member (car s) '("G-CAT" "G-BETONG"))
      (setq bd (max bd (- mainv (min (nth 2 s) (nth 4 s)))))))
  (if best (md:log (strcat "  Mat tuong chinh tai v=" (md:fmt mainv) ", " (itoa (length cands)) " phan dua ra/them bac")) (md:log "  KHONG tim thay mat tuong chinh (kiem tra 2 diem pick)"))
  (list k mainv mainit (reverse cands) loc bd))

;; ky hieu truc: lay ten theo VI TRI DOC MAT NHA (u) - ky hieu truc nam tren duong truc vuong goc mat nha
(defun md:axes-in (ss d / i e ed ip lbl u v best1 best2 s1 s2)
  (setq s1 1e9 s2 1e9)
  (repeat (setq i (sslength ss))
    (setq e (ssname ss (setq i (1- i))) ed (entget e))
    (if (and (= (strcase (cdr (assoc 0 ed))) "INSERT") (= (strcase (cdr (assoc 2 ed))) "KY HIEU TRUC") (= (cdr (assoc 66 ed)) 1))
      (progn
        (setq ip (cdr (assoc 10 ed)) lbl nil)
        (foreach a (vlax-invoke (vlax-ename->vla-object e) 'GetAttributes)
          (if (= (vla-get-TagString a) "1") (setq lbl (vla-get-TextString a))))
        (setq u (md:U (car ip) (cadr ip)) v (md:V (car ip) (cadr ip)))
        (if (and lbl (< (abs v) 20000.0))
          (progn
            (if (and (< (abs u) 600.0) (< (+ (abs u) (* 0.01 (abs v))) s1)) (setq s1 (+ (abs u) (* 0.01 (abs v))) best1 lbl))
            (if (and (< (abs (- u d)) 600.0) (< (+ (abs (- u d)) (* 0.01 (abs v))) s2)) (setq s2 (+ (abs (- u d)) (* 0.01 (abs v))) best2 lbl)))))))
  (list best1 best2))
(defun md:find-axes (ss p1 p2 / d r ss2)
  (setq d (distance (list (car p1) (cadr p1)) (list (car p2) (cadr p2))))
  (setq r (md:axes-in ss d))
  (if (not (and (car r) (cadr r)))
    (progn
      (setq ss2 (ssget "_X" '((0 . "INSERT") (2 . "ky hieu truc"))))
      (if ss2 (setq r (list (if (car r) (car r) (car (md:axes-in ss2 d))) (if (cadr r) (cadr r) (cadr (md:axes-in ss2 d))))))))
  (md:log (strcat "Truc nhan dien: trai=" (if (car r) (car r) "?") " phai=" (if (cadr r) (cadr r) "?")))
  r)

;; ---------------------------------------------------------------- ve co ban
(defun md:L (lay x1 y1 x2 y2) (kt:line (md:X x1) (md:Y y1) (md:X x2) (md:Y y2) lay))
(defun md:TIM (x1 y1 x2 y2 / e)
  (setq e (kt:line (md:X x1) (md:Y y1) (md:X x2) (md:Y y2) "G-Tim"))
  (if e (entmod (append (entget e) (list (cons 48 0.5))))) e)
(defun md:PL (lay closed pts) (kt:pl (mapcar '(lambda (p) (list (md:X (car p)) (md:Y (cadr p)))) pts) closed lay))
(defun md:RC (lay x1 y1 x2 y2) (md:PL lay T (list (list x1 y1) (list x2 y1) (list x2 y2) (list x1 y2))))
(defun md:norm (a) (while (< a 0) (setq a (+ a 360.0))) (while (>= a 360) (setq a (- a 360.0))) a)
(defun md:ARC (lay cx cy r a0 a1)
  (entmakex (list '(0 . "ARC") '(100 . "AcDbEntity") (cons 8 lay) '(100 . "AcDbCircle")
                  (list 10 (md:X cx) (md:Y cy) 0.0) (cons 40 (float r))
                  '(100 . "AcDbArc") (cons 50 (* pi (/ (md:norm a0) 180.0))) (cons 51 (* pi (/ (md:norm a1) 180.0))))))
(defun md:deg (rad) (* 180.0 (/ rad pi)))
(defun md:ang (dy dx) (md:deg (atan dy dx)))

;; --- block mau cao do (kieu tam giac) chep tu ban mau o vung MAU PHAN KIEN TRUC ---
(defun md:find-cos ( / ss i e best bx x)
  (setq ss (ssget "_X" '((0 . "INSERT") (8 . "G-Others"))) best nil bx 1e99)
  (if ss
    (repeat (setq i (sslength ss))
      (setq e (ssname ss (setq i (1- i))))
      (if (and (= (cdr (assoc 66 (entget e))) 1)
               (vl-some '(lambda (a) (member (strcase (vla-get-TagString a)) '("+22.00" "+24.000")))
                        (vlax-invoke (vlax-ename->vla-object e) 'GetAttributes)))
        (progn (setq x (car (cdr (assoc 10 (entget e)))))
               (if (< x bx) (setq bx x best e))))))
  best)
(defun md:COS (x y sx val / src o)
  (if (not *md-cos*) (setq *md-cos* (md:find-cos)))
  (if *md-cos*
    (progn
      (setq src (vlax-ename->vla-object *md-cos*))
      (setq o (vla-copy src))
      (vla-move o (vla-get-InsertionPoint o) (vlax-3d-point (list (md:X x) (md:Y y) 0.0)))
      (vla-put-XScaleFactor o (float sx)) (vla-put-YScaleFactor o (abs (float sx))) (vla-put-ZScaleFactor o (abs (float sx)))
      (foreach a (vlax-invoke o 'GetAttributes)
        (if (member (strcase (vla-get-TagString a)) '("+22.00" "+24.000")) (vla-put-TextString a val)))
      (vlax-vla-object->ename o))
    (progn (md:log "Khong tim thay block mau cao do (G-Others) trong ban ve.") nil)))

(defun md:DIMV (vals base side off row / x xd ents leg)
  (setq x (md:X base) xd (+ x (* side off)))
  (setq ents (kt:dimchainy (mapcar 'md:Y vals) x xd))
  (setq leg (* (if (= row 0) 1.2 1.0) *md-dli*))
  (kt:cutdim ents (list (- xd (* side leg)) (md:Y (car vals)))))
(defun md:DIMH (vals yl row / ents leg)
  (setq ents (kt:dimchainx (mapcar 'md:X vals) (md:Y *md-cs*) (md:Y yl)))
  (setq leg (* (if (= row 0) 1.2 1.0) *md-dli*))
  (kt:cutdim ents (list (md:X (car vals)) (+ (md:Y yl) leg))))
(defun md:AX (name x y / e)
  (setq e (kt:ins "ky hieu truc" (md:X x) (md:Y y) *md-k* 0 "G-Thay"))
  (kt:att e "1" name) e)
(defun md:TITLE (x y s / e)
  (setq e (kt:text (md:X x) (md:Y y) s (* 400.0 *md-k*) "Thang - Tieu De" "G-Text"))
  (vla-put-Alignment (vlax-ename->vla-object e) acAlignmentMiddleCenter)
  (vla-put-TextAlignmentPoint (vlax-ename->vla-object e) (kt:pt (md:X x) (md:Y y)))
  e)
(defun md:FRAME (ten so / e sc)
  (setq sc (/ *md-n* (/ 43467.37 420.0)))
  (setq e (kt:ins "KHUNG LAM VIEC" (- *md-ox* (* 9232.0 (/ *md-n* 60.0))) (+ *md-oy* (* 13961.0 (/ *md-n* 60.0))) sc 0 "G-Khung"))
  (kt:att e "TEN" ten) (kt:att e "SO" so) e)

;; ---------------------------------------------------------------- du lieu: ban ghi
;; PROJ = (fl typ u1 u2 depth vface items)   typ: K khoi dua ra co tuong, B ban cong, T them/bac, X bo
;; OPEN = (fl typ u1 u2 z0 h arch)           typ: D cua di, S cua so, L lo trong (loggia/o thoang), X bo
(defun md:flz (k) (if (> k *md-nf*) *md-roof* (nth (1- k) *md-flv*)))

(defun md:open-default (k typ u1 u2 arch / z0 h)
  (cond ((= typ "D") (setq z0 0.0 h *md-hD*))
        ((= typ "S") (setq z0 *md-sill* h *md-hS*))
        ((= typ "H") (setq z0 0.0 h *md-rail*))
        ((= typ "M") (setq z0 0.0 h *md-hM*))
        (T (setq z0 0.0 h *md-hL*)))
  (list k typ u1 u2 z0 h arch))

(defun md:make-openings (sc projs / k mainv mainit loc ks cov gp op u1 u2 typ out kgaps cut)
  (setq k (car sc) mainv (nth 1 sc) mainit (nth 2 sc) loc (nth 4 sc))
  ;; lan can tren ban cong B: G-Thay = tuong lung (M), G-Cua = tay vin (H)
  (foreach p projs
    (if (and (= (car p) k) (= (cadr p) "B"))
      (progn
        (foreach lay '(("G-THAY" "M") ("G-CUA" "H"))
          (foreach c (md:cover (vl-remove-if-not '(lambda (q) (>= (nth 3 q) (- (nth 5 p) 150.0))) (nth 6 p)) (list (car lay)) (nth 2 p) (nth 3 p))
            (if (>= (- (cadr c) (car c)) 100.0)
              (setq out (cons (md:open-default k (cadr lay) (md:r10 (car c)) (md:r10 (cadr c)) nil) out))))))))
  ;; o cua tren mat phang K (khoi dua ra)
  (foreach p projs
    (if (and (= (car p) k) (= (cadr p) "K"))
      (progn
        (setq cov (md:cover (nth 6 p) '("G-CAT" "G-BETONG") (nth 2 p) (nth 3 p)))
        (foreach g (md:gaps cov (nth 2 p) (nth 3 p) 300.0)
          (setq u1 (md:r10 (car g)) u2 (md:r10 (cadr g)))
          (setq typ (md:classify loc u1 u2 (nth 5 p) T))
          (setq out (cons (md:open-default k typ u1 u2 nil) out))
          (setq kgaps (cons (list u1 u2) kgaps))
          (setq cut (cons (list (nth 2 p) (nth 3 p)) cut))))))
  ;; o cua tren mat tuong chinh
  (if mainit
    (progn
      (setq cov (md:cover mainit '("G-CAT" "G-BETONG") 0.0 *md-L*))
      (foreach g (md:gaps cov 0.0 *md-L* 300.0)
        (setq u1 (md:r10 (car g)) u2 (md:r10 (cadr g)))
        (setq ks nil)
        ;; neu nam sau khoi K: chi giu phan nhin thay qua o mo cua K
        (if (vl-some '(lambda (c) (and (> (/ (+ u1 u2) 2.0) (car c)) (< (/ (+ u1 u2) 2.0) (cadr c)))) cut)
          (progn
            (foreach kg kgaps
              (if (and (> (/ (+ u1 u2) 2.0) (car kg)) (< (/ (+ u1 u2) 2.0) (cadr kg)))
                (setq ks kg)))
            (if ks (setq u1 (max u1 (car ks)) u2 (min u2 (cadr ks))) (setq u1 nil))))
        (if (and u1 (> (- u2 u1) 250.0))
          (progn
            (setq typ (md:classify loc u1 u2 mainv nil))
            (setq out (cons (md:open-default k typ u1 u2 nil) out)))))))
  (vl-sort (reverse out) '(lambda (a b) (< (nth 2 a) (nth 2 b)))))

;; ---------------------------------------------------------------- in bang + sua
(defun md:print-proj (lst / i)
  (md:log "  STT  Tang  Loai  Tu u1..u2 (mm)        Dua ra")
  (setq i 0)
  (foreach p lst
    (setq i (1+ i))
    (md:log (strcat "  " (itoa i) "    T" (itoa (nth 0 p)) "    " (nth 1 p) "     " (md:fmt (nth 2 p)) " .. " (md:fmt (nth 3 p)) "     " (md:fmt (nth 4 p)))))
  (md:log "  (K = khoi dua ra co tuong/loggia, B = ban cong+lan can, T = them/bac tam cap, X = bo)"))
(defun md:print-open (lst / i)
  (md:log "  STT  Tang  Loai  u1..u2 (rong)             Day cua(so voi san)  Cao   Vom")
  (setq i 0)
  (foreach p lst
    (setq i (1+ i))
    (md:log (strcat "  " (itoa i) "    T" (itoa (nth 0 p)) "    " (nth 1 p) "     " (md:fmt (nth 2 p)) " .. " (md:fmt (nth 3 p))
                    " (" (md:fmt (- (nth 3 p) (nth 2 p))) ")     " (md:fmt (nth 4 p)) "     " (md:fmt (nth 5 p)) "     " (if (nth 6 p) "co" "khong"))))
  (md:log "  (D = cua di, S = cua so, L = lo trong loggia/o thoang, X = bo)"))

(defun md:edit-proj (lst / s idx p typ)
  (md:print-proj lst)
  (setq s (md:ask-str "Nhap STT can sua (Enter = xong)" ""))
  (while (/= s "")
    (setq idx (1- (atoi s)))
    (if (and (>= idx 0) (< idx (length lst)))
      (progn
        (setq p (nth idx lst))
        (setq typ (strcase (md:ask-str "Loai (K/B/T/X)" (nth 1 p))))
        (setq p (md:subst-nth 1 typ p))
        (setq p (md:subst-nth 2 (md:ask-r10 "u1 (mm)" (nth 2 p)) p))
        (setq p (md:subst-nth 3 (md:ask-r10 "u2 (mm)" (nth 3 p)) p))
        (setq p (md:subst-nth 4 (md:ask-r10 "Do dua ra (mm)" (nth 4 p)) p))
        (setq lst (md:subst-nth idx p lst))
        (md:print-proj lst))
      (md:log "STT khong hop le."))
    (setq s (md:ask-str "Nhap STT can sua (Enter = xong)" "")))
  lst)

(defun md:edit-open (lst / s idx p typ arch k)
  (md:print-open lst)
  (setq s (md:ask-str "Nhap STT can sua, 0 = them o cua moi (Enter = xong)" ""))
  (while (/= s "")
    (setq idx (1- (atoi s)))
    (cond
      ((= (atoi s) 0)
       (setq k (fix (md:ask-num "Them o cua o tang so" 1)))
       (setq p (md:open-default k "D" 0.0 1000.0 nil))
       (setq lst (append lst (list p)) idx (1- (length lst))))
      ((and (>= idx 0) (< idx (length lst))) (setq p (nth idx lst)))
      (T (setq p nil) (md:log "STT khong hop le.")))
    (if p
      (progn
        (setq typ (strcase (md:ask-str "Loai (D/S/L/X; them V neu cua vom, vd DV)" (strcat (nth 1 p) (if (nth 6 p) "V" "")))))
        (setq arch (and (> (strlen typ) 1) (= (substr typ 2 1) "V")))
        (setq typ (substr typ 1 1))
        (setq p (md:subst-nth 1 typ p) p (md:subst-nth 6 arch p))
        (setq p (md:subst-nth 2 (md:ask-r10 "u1 (mm)" (nth 2 p)) p))
        (setq p (md:subst-nth 3 (md:ask-r10 "u2 (mm)" (nth 3 p)) p))
        (setq p (md:subst-nth 4 (md:ask-r10 "Day cua so voi mat san (mm)" (nth 4 p)) p))
        (setq p (md:subst-nth 5 (md:ask-r10 "Chieu cao cua (mm)" (nth 5 p)) p))
        (setq lst (md:subst-nth idx p lst))
        (md:print-open lst)))
    (setq s (md:ask-str "Nhap STT can sua, 0 = them o cua moi (Enter = xong)" "")))
  lst)

;; ---------------------------------------------------------------- ve cac thanh phan
;; vom: cung di qua 2 diem (x1,z) (x2,z) va dinh tai zt, do cao cung r
(defun md:arc-rise (w h / rs) (setq rs (if (> *md-rise* 0) *md-rise* (/ w 2.0))) (min rs h))

(defun md:draw-open (o / k typ u1 u2 zb zt w rs rad zc mw hw ro dzo zs xl xr)
  (setq k (nth 0 o) typ (nth 1 o) u1 (nth 2 o) u2 (nth 3 o))
  (setq zb (+ (md:flz k) (nth 4 o)) zt (+ zb (nth 5 o)) w (- u2 u1))
  (cond
    ((not (nth 6 o))
     (md:RC "G-Manh" u1 zb u2 zt))
    (T
     (setq rs (md:arc-rise w (nth 5 o)))
     (setq rad (/ (+ (/ (* w w) 4.0) (* rs rs)) (* 2.0 rs)) zc (- zt rad))
     (md:PL "G-Manh" nil (list (list u1 (- zt rs)) (list u1 zb) (list u2 zb) (list u2 (- zt rs))))
     (md:ARC "G-Manh" (/ (+ u1 u2) 2.0) zc rad (md:ang (- rad rs) (/ w 2.0)) (md:ang (- rad rs) (- (/ w 2.0))))))
  ;; phao chi quanh cua (chi cua di / cua so)
  (setq mw *md-mw*)
  (if (and (> mw 0) (member typ '("D" "S")))
    (progn
      (setq xl (- u1 mw) xr (+ u2 mw))
      (cond
        ((not (nth 6 o))
         (if (= typ "S")
           (md:RC "G-Nho" xl (- zb mw) xr (+ zt mw))
           (md:PL "G-Nho" nil (list (list xl zb) (list xl (+ zt mw)) (list xr (+ zt mw)) (list xr zb)))))
        (T
         (setq hw (+ (/ w 2.0) mw) ro (+ rad mw) dzo (sqrt (max 0.0 (- (* ro ro) (* hw hw)))) zs (+ zc dzo))
         (if (= typ "S")
           (md:PL "G-Nho" nil (list (list xl zs) (list xl (- zb mw)) (list xr (- zb mw)) (list xr zs)))
           (progn (md:L "G-Nho" xl zb xl zs) (md:L "G-Nho" xr zb xr zs)))
         (md:ARC "G-Nho" (/ (+ u1 u2) 2.0) zc ro (md:ang dzo hw) (md:ang dzo (- hw))))))))

(defun md:draw-proj (p / k typ u1 u2 d zf zb zt up above)
  (setq k (nth 0 p) typ (nth 1 p) u1 (nth 2 p) u2 (nth 3 p) zf (md:flz k))
  (cond
    ((= typ "K")
     (setq zb (- zf *md-slabK*))
     (setq zt (if (< k *md-nf*) (- (md:flz (1+ k)) *md-slabK*) *md-roof*))
     (md:L "G-Thay" u1 zb u2 zb)
     (if (> u1 1.0) (md:L "G-Thay" u1 zb u1 zt))
     (if (< u2 (- *md-L* 1.0)) (md:L "G-Thay" u2 zb u2 zt))
     ;; duong dinh khoi: bo qua neu tang tren co khoi K phu len
     (setq above nil)
     (foreach q *md-proj*
       (if (and (= (car q) (1+ k)) (= (cadr q) "K") (<= (nth 2 q) (+ u1 10.0)) (>= (nth 3 q) (- u2 10.0))) (setq above T)))
     (if (not above) (md:L "G-Thay" u1 zt u2 zt)))
    ((= typ "B")
     (setq zb (- zf *md-slabB*))
     (md:RC "G-Thay" u1 zb u2 zf)
     (md:RC "G-Manh" u1 zf u2 (+ zf *md-rail*)))
    ((= typ "T")
     (setq d (fix (+ 0.5 (/ (abs *md-cs*) *md-rise-bac*))))
     (md:L "G-Manh" u1 *md-cs* u1 0.0)
     (md:L "G-Manh" u2 *md-cs* u2 0.0)
     (setq zb 1)
     (while (< zb d)
       (md:L "G-Manh" u1 (+ *md-cs* (* zb *md-rise-bac*)) u2 (+ *md-cs* (* zb *md-rise-bac*)))
       (setq zb (1+ zb)))))
  T)

;; wipeout (che nen phia sau lan can khung thep) tren layer G-Cua
(defun md:wipe (x1 y1 x2 y2 / e old r)
  (setq e (md:RC "G-Cua" x1 y1 x2 y2) old (getvar "CLAYER"))
  (setvar "CLAYER" "G-Cua")
  (setq r (vl-catch-all-apply '(lambda () (command "_.WIPEOUT" "_P" e "_Y"))))
  (while (> (getvar "CMDACTIVE") 0) (command))
  (if (vl-catch-all-error-p r)
    (md:log "Khong tao duoc WIPEOUT (kiem tra lenh WIPEOUT trong CAD).")
    (if (entlast) (vl-catch-all-apply 'vla-put-Layer (list (vlax-ename->vla-object (entlast)) "G-Cua"))))
  (setvar "CLAYER" old))

;; lan can: M = tuong lung xay (G-Thay), H = lan can tay vin (G-Cua): kinh hoac khung thep hop
(defun md:draw-rail (o / k typ u1 u2 zf g top ts n w c i sp vw)
  (setq k (nth 0 o) typ (nth 1 o) u1 (nth 2 o) u2 (nth 3 o) zf (md:flz k))
  (cond
    ((= typ "M") (md:RC "G-Manh" u1 zf u2 (+ zf (nth 5 o))))
    (T
     (setq g *md-gco* top (+ zf (nth 5 o)) ts *md-ts* w (- u2 u1) sp *md-sp* vw *md-vw*)
     (if (> g 0) (md:RC "G-Manh" u1 zf u2 (+ zf g)))
     (if (= *md-ltype* 1)
       (progn
         (md:RC "G-Cua" u1 (+ zf g) u2 top)
         (if (and *md-tay* (> ts 0)) (md:L "G-Cua" u1 (- top ts) u2 (- top ts))))
       (progn
         (md:wipe u1 (+ zf g) u2 top)
         (md:RC "G-Cua" u1 (- top ts) u2 top)
         (setq n (max 1 (fix (/ w (max 10.0 sp)))) i 0)
         (while (< i n)
           (setq c (+ u1 (/ (- w (* (1- n) sp)) 2.0) (* i sp)))
           (md:RC "G-Cua" (- c (/ vw 2.0)) (+ zf g) (+ c (/ vw 2.0)) (- top ts))
           (setq i (1+ i)))))))
  T)

;; khoi tuong (G-Cat) tren mat bang -> cac doan [u1,u2]; goi len den day dam ban cong tang tren
(defun md:make-walls (sc projs / k mainit out mid)
  (setq k (car sc) mainit (nth 2 sc))
  (foreach iv (md:cover mainit '("G-CAT" "G-BETONG") 0.0 *md-L*)
    (setq mid (/ (+ (car iv) (cadr iv)) 2.0))
    (if (and (>= (- (cadr iv) (car iv)) 100.0)
             (not (vl-some '(lambda (q) (and (= (car q) k) (= (cadr q) "K") (> mid (nth 2 q)) (< mid (nth 3 q)))) projs)))
      (setq out (cons (list k (md:r10 (car iv)) (md:r10 (cadr iv))) out))))
  (foreach q projs
    (if (and (= (car q) k) (member (cadr q) '("K" "B")))
      (foreach iv (md:cover (nth 6 q) '("G-CAT" "G-BETONG") (nth 2 q) (nth 3 q))
        (if (>= (- (cadr iv) (car iv)) 100.0)
          (setq out (cons (list k (md:r10 (car iv)) (md:r10 (cadr iv))) out))))))
  (reverse out))
(defun md:draw-wall (w / k u1 u2 zf zt beam mid)
  (setq k (car w) u1 (cadr w) u2 (caddr w) zf (md:flz k) mid (/ (+ u1 u2) 2.0))
  (if (>= k *md-nf*)
    (setq zt *md-roof*)
    (progn
      (setq beam 0.0)
      (foreach q *md-proj*
        (if (and (= (car q) (1+ k)) (> mid (nth 2 q)) (< mid (nth 3 q)))
          (cond ((= (cadr q) "K") (setq beam (max beam *md-slabK*)))
                ((= (cadr q) "B") (setq beam (max beam *md-slabB*))))))
      (setq zt (- (md:flz (1+ k)) beam))))
  (if (> zt zf)
    (foreach u (list u1 u2)
      (if (and (> u 1.0) (< u (- *md-L* 1.0))) (md:L "G-Thay" u zf u zt))))
  T)

;; mat bang mai: doan tuong (parapet) + lan can tren mai
(defun md:roof-info (sc / mainit walls rails cov gp)
  (setq mainit (nth 2 sc))
  (setq cov (md:cover mainit '("G-CAT" "G-BETONG") 0.0 *md-L*))
  (foreach iv cov (if (>= (- (cadr iv) (car iv)) 100.0) (setq walls (cons (list (md:r10 (car iv)) (md:r10 (cadr iv))) walls))))
  (foreach gp (md:gaps cov 0.0 *md-L* 300.0)
    (cond
      ((>= (md:hcover (nth 4 sc) (car gp) (cadr gp) (nth 1 sc) "G-CUA") 0.5)
       (setq rails (cons (md:open-default (1+ *md-nf*) "H" (md:r10 (car gp)) (md:r10 (cadr gp)) nil) rails)))
      ((>= (md:hcover (nth 4 sc) (car gp) (cadr gp) (nth 1 sc) "G-THAY") 0.5)
       (setq rails (cons (md:open-default (1+ *md-nf*) "M" (md:r10 (car gp)) (md:r10 (cadr gp)) nil) rails)))))
  (list (reverse walls) (reverse rails)))

;; moc cao do ben TRAI: lat guong qua truc Y (chu nam ngoai, ben trai)
(defun md:COSL (x y sx val / o m mm pt a)
  (if (not *md-cos*) (setq *md-cos* (md:find-cos)))
  (if (not *md-cos*)
    nil
    (progn
      (setq o (vla-copy (vlax-ename->vla-object *md-cos*)))
      (vla-move o (vla-get-InsertionPoint o) (vlax-3d-point (list (md:X x) (md:Y y) 0.0)))
      (vla-put-XScaleFactor o (abs (float sx))) (vla-put-YScaleFactor o (abs (float sx))) (vla-put-ZScaleFactor o (abs (float sx)))
      (foreach a (vlax-invoke o 'GetAttributes)
        (if (member (strcase (vla-get-TagString a)) '("+22.00" "+24.000")) (vla-put-TextString a val)))
      (setq mm (getvar "MIRRTEXT"))
      (setvar "MIRRTEXT" 0)
      (setq m (vla-Mirror o (vlax-3d-point (list (md:X x) (md:Y y) 0.0)) (vlax-3d-point (list (md:X x) (+ (md:Y y) 100.0) 0.0))))
      (vla-Delete o)
      (setvar "MIRRTEXT" mm)
      (foreach a (vlax-invoke m 'GetAttributes)
        (if (and (member (strcase (vla-get-TagString a)) '("+22.00" "+24.000")) (= (vla-get-Alignment a) 0))
          (progn
            (setq pt (vlax-safearray->list (vlax-variant-value (vla-get-InsertionPoint a))))
            (vla-put-Alignment a acAlignmentRight)
            (vla-put-TextAlignmentPoint a (vlax-3d-point pt)))))
      (vlax-vla-object->ename m))))

;; luu / nap thong so (moi ban ve 1 file MDKT_thong_so.lsp canh file DWG)
(setq *md-nosave* '("nm" "axl" "axr" "lvl" "inner" "lv" "roof"))
(defun md:param-file () (strcat (getvar "DWGPREFIX") "MDKT_thong_so.lsp"))
(defun md:load-params ( / fn)
  (setq *md-saved* nil fn (md:param-file))
  (if (findfile fn) (vl-catch-all-apply 'load (list fn)))
  (if (not (listp *md-saved*)) (setq *md-saved* nil)))
(defun md:save-params (res / f)
  (foreach r res
    (if (not (member (car r) *md-nosave*))
      (if (assoc (car r) *md-saved*)
        (setq *md-saved* (subst r (assoc (car r) *md-saved*) *md-saved*))
        (setq *md-saved* (cons r *md-saved*)))))
  (setq f (open (md:param-file) "w"))
  (if f (progn (princ "(setq *md-saved* '" f) (prin1 *md-saved* f) (princ ")" f) (close f))))

;; ---------------------------------------------------------------- BANG NHAP (DCL, dien 1 lan)
;; secs = list of (title ncols rows) ; rows = list of row ; row = list of fields (key label default width)
(defun md:dcl-row (f row)
  (write-line "      : row {" f)
  (foreach fd row
    (setq *md-keys* (append *md-keys* (list (car fd))))
    (write-line (strcat "        : edit_box { key = \"" (car fd) "\"; label = \"" (cadr fd) "\"; edit_width = " (itoa (nth 3 fd)) "; }") f))
  (write-line "      }" f))
(defun md:dcl-cols (f ncols rows / per i chunk)
  (if (<= ncols 1)
    (foreach r rows (md:dcl-row f r))
    (progn
      (setq per (fix (/ (+ (length rows) ncols -1) ncols)) i 0)
      (write-line "      : row {" f)
      (while (< i (length rows))
        (write-line "      : column {" f)
        (setq chunk 0)
        (while (and (< chunk per) (< (+ i chunk) (length rows)))
          (md:dcl-row f (nth (+ i chunk) rows))
          (setq chunk (1+ chunk)))
        (write-line "      }" f)
        (setq i (+ i per)))
      (write-line "      }" f))))
(defun md:form-get ()
  (setq *md-res* (mapcar '(lambda (k) (cons k (get_tile k))) *md-keys*)))
(defun md:dcl-sec (f sc)
  (write-line "    : boxed_column {" f)
  (write-line (strcat "      label = \"" (car sc) "\";") f)
  (md:dcl-cols f (cadr sc) (nth 2 sc))
  (write-line "    }" f))
(defun md:def (fd save)
  (if (and save (assoc (car fd) *md-saved*)) (cdr (assoc (car fd) *md-saved*)) (caddr fd)))
(defun md:form (title secs layout save / fn f id ok i)
  (setq fn (vl-filename-mktemp "mdkt" nil ".dcl") f (open fn "w") *md-keys* nil *md-res* nil)
  (write-line "mdkt_form : dialog {" f)
  (write-line (strcat "  label = \"" title "\";") f)
  (if (= layout "grid")
    (progn
      (write-line "  : column {" f)
      (setq i 0)
      (while (< i (length secs))
        (write-line "    : row {" f)
        (md:dcl-sec f (nth i secs))
        (if (< (1+ i) (length secs)) (md:dcl-sec f (nth (1+ i) secs)))
        (write-line "    }" f)
        (setq i (+ i 2)))
      (write-line "  }" f))
    (progn
      (write-line (strcat "  : " layout " {") f)
      (foreach sc secs (md:dcl-sec f sc))
      (write-line "  }" f)))
  (write-line "  ok_cancel;" f)
  (write-line "}" f)
  (close f)
  (setq id (load_dialog fn))
  (if (or (< id 0) (not (new_dialog "mdkt_form" id)))
    (progn (md:log "Khong mo duoc hop thoai DCL.") (exit)))
  (foreach sc secs
    (foreach r (nth 2 sc)
      (foreach fd r (set_tile (car fd) (md:def fd save)))))
  (action_tile "accept" "(md:form-get) (done_dialog 1)")
  (action_tile "cancel" "(done_dialog 0)")
  (setq ok (start_dialog))
  (unload_dialog id)
  (vl-file-delete fn)
  (if (and (= ok 1) save) (md:save-params *md-res*))
  (if (= ok 1) *md-res* nil))
(defun md:fv (res key) (cdr (assoc key res)))
(defun md:fn (res key) (md:r10 (atof (md:fv res key))))
(defun md:trim (s) (vl-string-trim " " s))
(defun md:fld (key lab def w) (list key lab def w))

(defun md:err (msg)
  (md:log (strcat "LOI: " msg " | buoc: " (if *md-step* *md-step* "?")))
  (if *md-lf* (progn (close *md-lf*) (setq *md-lf* nil)))
  (setq *error* *md-old-err*)
  (princ))

;; ---------------------------------------------------------------- lenh chinh
(defun c:MDKT ( / k sc scans projs c typ cov depth lv x lvl inner offx axl axr nm so n opn allu cuts
                 ptop ph pov zvert ang ridge hroof rtype p0 dxfile z1 res secs rows i p o fl dflt-lv rdep
                 rsc rinfo roofw rrails)
  (if (not kt:line) (progn (alert "helpers.lsp nhung san bi loi khi nap.") (exit)))
  (setq *md-old-err* *error* *error* md:err *md-step* "bat dau")
  (setq *md-lf* (open (strcat (getvar "DWGPREFIX") "MDKT.log") "a"))
  (md:log (strcat "== MDKT V3 " (rtos (getvar "CDATE") 2 4)))
  (md:load-params)
  (setq *md-proj* nil *md-opn* nil *md-walls* nil)
  ;; 1. so tang + quet
  (setq *md-nf* (fix (md:ask-num "So tang can ve len mat dung (khong tinh mai)" 2)))
  (setq k 1 scans nil)
  (while (<= k *md-nf*)
    (setq *md-step* (strcat "quet tang " (itoa k)))
    (setq scans (append scans (list (md:scan-floor k))))
    (setq k (1+ k)))
  (setq *md-step* "quet mat bang mai")
  (setq rsc (md:scan-floor (1+ *md-nf*)))
  (if rsc (setq rinfo (md:roof-info rsc) roofw (car rinfo) rrails (cadr rinfo)))
  (if rsc (md:log (strcat "Mat bang mai: " (itoa (length roofw)) " doan tuong chan mai, " (itoa (length rrails)) " doan lan can")))
  ;; 2. BANG THONG SO 1
  (setq *md-step* "bang thong so 1")
  (setq dflt-lv (list 0.0))
  (setq k 2)
  (while (<= k *md-nf*) (setq dflt-lv (append dflt-lv (list (+ (last dflt-lv) (if (= k 2) 3900.0 3600.0))))) (setq k (1+ k)))
  (setq rdep (md:r10 (nth 5 (car scans))))
  (setq secs
    (list
      (list "Cao do (mm)" 1
        (list (list (md:fld "cs" "Cot san/via he (so voi +-0.000)" "-450" 8))
              (list (md:fld "lv" "San cac tang (tang 1 = 0)" (md:numstr dflt-lv) 16))
              (list (md:fld "roof" "San mai / dinh tuong tang tren cung" (rtos (+ (last dflt-lv) 3600.0) 2 0) 8))
              (list (md:fld "slabK" "Day san+dam khoi dua ra K" "300" 8))
              (list (md:fld "slabB" "Day dam/ban san ban cong B" "100" 8))
              (list (md:fld "rbac" "Cao moi bac tam cap" "150" 8))))
      (list "Cua (mm)" 1
        (list (list (md:fld "hD" "Cao cua di" "2700" 8))
              (list (md:fld "sill" "Be cua so (day cach san)" "900" 8))
              (list (md:fld "hS" "Cao cua so" "1500" 8))
              (list (md:fld "hL" "Cao lo trong loggia/o thoang" "2700" 8))
              (list (md:fld "rise" "Cao cung vom (0 = nua tron)" "0" 8))
              (list (md:fld "mw" "BE RONG phao chi cua (0 = khong)" "100" 8))
              (list (md:fld "mt" "DAY dap phao chi cua" "20" 8))))
      (list "Mai / phao (mm)" 1
        (list (list (md:fld "rtype" "Kieu mai 1=bang 2=doc hoi 3=doc 0=khong" "1" 4))
              (list (md:fld "hroof" "Cao tuong xay chan mai (kieu 1)" "600" 8))
              (list (md:fld "ph" "Cao phao dinh tuong (0 = khong)" "150" 8))
              (list (md:fld "pov" "Phao dinh / mai dua ra moi ben" "50" 8))
              (list (md:fld "ang" "Do doc mai (do, kieu 2,3)" "30" 8))
              (list (md:fld "rdep" "Chieu sau mai theo huong doc (kieu 3)" (itoa rdep) 8))
              (list (md:fld "gio" "Phao ngang tai san tang tren (0 = khong)" "0" 8))))
      (list "Lan can (mm)" 1
        (list (list (md:fld "rail" "Cao lan can tay vin (tu cot san)" "1100" 8))
              (list (md:fld "hM" "Cao lan can xay tuong lung" "900" 8))
              (list (md:fld "gco" "Go xay chan lan can cao (0 = khong)" "100" 8))
              (list (md:fld "ltype" "Lan can tay vin: 1 = kinh, 2 = khung thep hop" "1" 4))
              (list (md:fld "tay" "Kinh co tay vin? (C/K)" "C" 4))
              (list (md:fld "ts" "Tay vin / hop ngang tren cao" "50" 8))
              (list (md:fld "vw" "Hop doc rong (khung thep)" "20" 8))
              (list (md:fld "sp" "Khoang cach tam hop doc" "100" 8))))))
  (setq res (md:form "MDKT V3 - Thong so (1/4)" secs "grid" T))
  (if (not res) (progn (md:log "Huy.") (md:err "huy") (exit)))
  (setq *md-cs* (md:fn res "cs"))
  (setq lv (md:nums (md:fv res "lv")))
  (if (and lv (= (length lv) (1- *md-nf*)) (/= (car lv) 0)) (setq lv (cons 0.0 lv)))
  (if (not lv) (setq lv (list 0.0)))
  (while (< (length lv) *md-nf*) (setq lv (append lv (list (+ (last lv) 3600.0)))))
  (setq *md-flv* (mapcar 'md:r10 lv))
  (setq *md-roof* (md:fn res "roof") *md-slabK* (md:fn res "slabK") *md-slabB* (md:fn res "slabB")
        *md-rise-bac* (max 10 (md:fn res "rbac"))
        *md-hD* (md:fn res "hD") *md-sill* (md:fn res "sill") *md-hS* (md:fn res "hS") *md-hL* (md:fn res "hL")
        *md-rise* (md:fn res "rise") *md-mw* (md:fn res "mw") *md-mt* (md:fn res "mt")
        rtype (fix (atof (md:fv res "rtype"))) hroof (md:fn res "hroof") ph (md:fn res "ph") pov (md:fn res "pov")
        ang (atof (md:fv res "ang")) rdep (md:fn res "rdep") *md-gio* (md:fn res "gio")
        *md-rail* (md:fn res "rail") *md-hM* (md:fn res "hM") *md-gco* (md:fn res "gco")
        *md-ltype* (fix (atof (md:fv res "ltype"))) *md-tay* (= (strcase (md:trim (md:fv res "tay"))) "C")
        *md-ts* (md:fn res "ts") *md-vw* (max 10 (md:fn res "vw")) *md-sp* (max 20 (md:fn res "sp")))
  (md:log (strcat "Cao do: san=" (md:fmt *md-cs*) " tang=" (md:numstr *md-flv*) " mai=" (md:fmt *md-roof*)))
  ;; 3. BANG 2: phan dua ra
  (setq *md-step* "bang phan dua ra")
  (foreach sc scans
    (foreach c (nth 3 sc)
      (setq typ (cond ((= (nth 4 c) "M") "T")
                      (T (progn
                           (setq cov (md:cover (nth 3 c) '("G-CAT" "G-BETONG") (nth 1 c) (nth 2 c)))
                           (setq depth 0.0)
                           (foreach x cov (setq depth (+ depth (- (cadr x) (car x)))))
                           (if (>= depth (* 0.25 (- (nth 2 c) (nth 1 c)))) "K" "B")))))
      (setq projs (cons (list (car sc) typ (md:r10 (nth 1 c)) (md:r10 (nth 2 c)) (md:r10 (- (car c) (nth 1 sc))) (car c) (nth 3 c)) projs))))
  (setq projs (reverse projs))
  (if projs
    (progn
      (setq rows nil i 0)
      (foreach p (append projs (list nil nil))
        (setq rows (append rows (list (list
          (md:fld (strcat "pf" (itoa i)) "Tang" (if p (itoa (nth 0 p)) "1") 3)
          (md:fld (strcat "pt" (itoa i)) "Loai" (if p (nth 1 p) "") 3)
          (md:fld (strcat "pa" (itoa i)) "u1" (if p (md:fmt (nth 2 p)) "0") 7)
          (md:fld (strcat "pb" (itoa i)) "u2" (if p (md:fmt (nth 3 p)) "0") 7)
          (md:fld (strcat "pd" (itoa i)) "Dua ra" (if p (md:fmt (nth 4 p)) "0") 6)))))
        (setq i (1+ i)))
      (setq res (md:form "MDKT V3 - Phan dua ra / them bac (2/4)"
                  (list (list "K = khoi dua ra co tuong/loggia | B = ban cong | T = them/bac | de trong hoac X = bo" 1 rows)) "column" nil))
      (if (not res) (progn (md:err "huy") (exit)))
      (setq projs (md:parse-proj res (length rows) projs scans))))
  (setq *md-proj* projs)
  ;; 4. BANG 3: o cua + lan can
  (setq *md-step* "bang o cua")
  (foreach sc scans (setq opn (append opn (md:make-openings sc *md-proj*))))
  (setq opn (append opn rrails))
  (setq rows nil i 0)
  (foreach o (append opn (list nil nil nil))
    (if (< i 30)
      (setq rows (append rows (list (list
        (md:fld (strcat "of" (itoa i)) "Tang" (if o (itoa (nth 0 o)) "1") 3)
        (md:fld (strcat "ot" (itoa i)) "Loai" (if o (strcat (nth 1 o) (if (nth 6 o) "V" "")) "") 4)
        (md:fld (strcat "oa" (itoa i)) "u1" (if o (md:fmt (nth 2 o)) "0") 6)
        (md:fld (strcat "ob" (itoa i)) "u2" (if o (md:fmt (nth 3 o)) "0") 6)
        (md:fld (strcat "oz" (itoa i)) "Day" (if o (md:fmt (nth 4 o)) "0") 5)
        (md:fld (strcat "oh" (itoa i)) "Cao" (if o (md:fmt (nth 5 o)) "0") 5))))))
    (setq i (1+ i)))
  (setq res (md:form "MDKT V3 - Bang o cua va lan can (3/4)"
              (list (list "D cua di | S cua so | L lo trong | H lan can tay vin | M lan can xay tuong lung | them V neu vom | de trong hoac X = bo | Tang = so tang (mai = tang cuoi + 1)" 2 rows)) "column" nil))
  (if (not res) (progn (md:err "huy") (exit)))
  (setq opn (md:parse-open res (length rows) opn))
  (setq *md-opn* opn)
  (foreach sc scans (setq *md-walls* (append *md-walls* (md:make-walls sc *md-proj*))))
  (md:log (strcat "Chot: " (itoa (length *md-proj*)) " phan dua ra, " (itoa (length *md-opn*)) " o cua/lan can, " (itoa (length *md-walls*)) " khoi tuong"))
  ;; 5. cot + thong so ban ve
  (setq *md-step* "bang ban ve")
  (setq ptop *md-roof* ridge *md-roof* zvert *md-roof*)
  (cond
    ((= rtype 1) (setq ptop (+ *md-roof* hroof) ridge ptop zvert (if (and (> ph 0) (not roofw)) (- ptop ph) (if roofw *md-roof* ptop))))
    ((= rtype 2) (setq ridge (md:r10 (+ *md-roof* (* (+ (/ *md-L* 2.0) pov) (/ (sin (* pi (/ ang 180.0))) (cos (* pi (/ ang 180.0))))))) ptop ridge))
    ((= rtype 3) (setq ridge (md:r10 (+ *md-roof* (* rdep (/ (sin (* pi (/ ang 180.0))) (cos (* pi (/ ang 180.0))))))) ptop ridge)))
  ;; cot ghi 2 ben: san cac tang, san mai, dinh tuong xay, dinh mai
  (setq lvl (list *md-cs* 0.0))
  (foreach z (cdr *md-flv*) (setq lvl (append lvl (list z))))
  (setq lvl (append lvl (list *md-roof*)))
  (if (> ptop *md-roof*) (setq lvl (append lvl (list ptop))))
  (if (and (> ridge *md-roof*) (/= ridge ptop)) (setq lvl (append lvl (list ridge))))
  (setq lvl (vl-sort (md:uniq (mapcar 'md:r10 lvl)) '<))
  ;; dim lop trong cung: cot tang, day dam dua ra, dinh lan can, dinh tuong xay
  (setq inner lvl)
  (foreach p *md-proj*
    (cond ((= (cadr p) "K") (setq inner (append inner (list (- (md:flz (car p)) *md-slabK*)))))
          ((= (cadr p) "B") (setq inner (append inner (list (- (md:flz (car p)) *md-slabB*)))))))
  (foreach o *md-opn*
    (if (member (cadr o) '("M" "H")) (setq inner (append inner (list (+ (md:flz (car o)) (nth 5 o)))))))
  (setq inner (vl-sort (md:uniq (mapcar 'md:r10 inner)) '<))
  (setq secs
    (list
      (list "Ban ve" 1
        (list (list (md:fld "nm" "Ten mat dung" (strcat "M\U+1EB6T \U+0110\U+1EE8NG TR\U+1EE4C " (if (car *md-axes*) (car *md-axes*) "A") "-" (if (cadr *md-axes*) (cadr *md-axes*) "B")) 34))
              (list (md:fld "n" "Ty le 1:N" "60" 6))
              (list (md:fld "so" "So to" "KT:03" 10))
              (list (md:fld "axl" "Truc ben TRAI (tu nhan dien)" (if (car *md-axes*) (car *md-axes*) "A") 6))
              (list (md:fld "axr" "Truc ben PHAI (tu nhan dien)" (if (cadr *md-axes*) (cadr *md-axes*) "B") 6))
              (list (md:fld "offx" "Khoang cach truc den mep nha" "110" 8))))
      (list "Cot (mm)" 1
        (list (list (md:fld "lvl" "Cot ghi 2 ben" (md:numstr lvl) 34))
              (list (md:fld "inner" "Dim lop trong cung" (md:numstr inner) 34))))))
  (setq res (md:form "MDKT V3 - Ban ve va cot (4/4)" secs "column" T))
  (if (not res) (progn (md:err "huy") (exit)))
  (setq nm (md:fv res "nm") n (max 1 (fix (atof (md:fv res "n")))) so (md:fv res "so")
        axl (md:fv res "axl") axr (md:fv res "axr") offx (md:fn res "offx"))
  (setq lvl (vl-sort (mapcar 'md:r10 (md:nums (md:fv res "lvl"))) '<))
  (setq inner (vl-sort (md:uniq (mapcar 'md:r10 (md:nums (md:fv res "inner")))) '<))
  (setq p0 (getpoint "\nPick diem goc +-0.000 (goc TRAI mep nha) de dat mat dung: "))
  (if (not p0) (progn (md:err "huy") (exit)))
  ;; 6. ve
  (setq *md-step* "chuan bi ve")
  (setq *md-ox* (car p0) *md-oy* (cadr p0) *md-cos* nil *md-n* n *md-k* (/ n 100.0) *md-dli* (* 500.0 (/ n 100.0)))
  (setvar "CMDECHO" 0)
  (kt:scale n)
  (setvar "CLAYER" "G-Dim")
  (foreach l '("G-Thay" "G-Manh" "G-Nho" "G-Tim" "G-Dim" "G-Text" "G-Others" "G-Khung" "G-Cua")
    (if (not (tblsearch "LAYER" l)) (md:log (strcat "CANH BAO: thieu layer " l))))
  (foreach b '("ky hieu truc" "KHUNG LAM VIEC")
    (if (not (tblsearch "BLOCK" b)) (md:log (strcat "CANH BAO: thieu block " b))))
  (setq *md-step* "ve luoi cao do va truc")
  (foreach z lvl (md:TIM -1700 z (+ *md-L* 1700) z))
  ;; truc doc: tu bong truc phia duoi len den duong cot cao nhat (G-Tim)
  (md:TIM offx (+ (- *md-cs* 1900) (* 344 *md-k*)) offx (last lvl))
  (md:TIM (- *md-L* offx) (+ (- *md-cs* 1900) (* 344 *md-k*)) (- *md-L* offx) (last lvl))
  (setq *md-step* "ve than nha")
  (md:L "G-Thay" -1500 *md-cs* (+ *md-L* 1500) *md-cs*)
  (md:L "G-Thay" 0 0 *md-L* 0)
  (md:L "G-Thay" 0 0 0 zvert)
  (md:L "G-Thay" *md-L* 0 *md-L* zvert)
  (setq *md-step* "ve mai")
  (cond
    ((and (= rtype 1) roofw)
     (foreach iv roofw
       (if (> ph 0)
         (progn (md:RC "G-Thay" (car iv) *md-roof* (cadr iv) (- ptop ph))
                (md:RC "G-Thay" (- (car iv) pov) (- ptop ph) (+ (cadr iv) pov) ptop))
         (md:RC "G-Thay" (car iv) *md-roof* (cadr iv) ptop)))
     (md:L "G-Thay" 0 *md-roof* *md-L* *md-roof*))
    ((= rtype 1)
     (if (> ph 0)
       (md:RC "G-Thay" (- pov) (- ptop ph) (+ *md-L* pov) ptop)
       (md:L "G-Thay" 0 ptop *md-L* ptop)))
    ((= rtype 2)
     (md:PL "G-Thay" nil (list (list (- pov) (md:r10 (- *md-roof* (* pov (/ (sin (* pi (/ ang 180.0))) (cos (* pi (/ ang 180.0)))))))) (list (/ *md-L* 2.0) ridge)
                               (list (+ *md-L* pov) (md:r10 (- *md-roof* (* pov (/ (sin (* pi (/ ang 180.0))) (cos (* pi (/ ang 180.0))))))))))
     (md:L "G-Thay" 0 *md-roof* *md-L* *md-roof*))
    ((= rtype 3)
     (md:RC "G-Thay" (- pov) (- *md-roof* 150) (+ *md-L* pov) ridge)
     (md:L "G-Manh" (- pov) *md-roof* (+ *md-L* pov) *md-roof*))
    (T (md:L "G-Thay" 0 *md-roof* *md-L* *md-roof*)))
  (setq *md-step* "ve phao san")
  (if (> *md-gio* 0)
    (foreach fl (cdr *md-flv*)
      (setq cuts nil)
      (foreach p *md-proj*
        (if (and (= (cadr p) "K") (< (abs (- (md:flz (car p)) fl)) 1.0)) (setq cuts (cons (list (nth 2 p) (nth 3 p)) cuts))))
      (foreach sg (md:subtract 0.0 *md-L* cuts)
        (md:L "G-Nho" (car sg) fl (cadr sg) fl)
        (md:L "G-Nho" (car sg) (- fl *md-gio*) (cadr sg) (- fl *md-gio*)))))
  (setq *md-step* "ve khoi tuong")
  (foreach w *md-walls* (md:draw-wall w))
  (setq *md-step* "ve phan dua ra")
  (foreach p *md-proj* (md:draw-proj p))
  (setq *md-step* "ve o cua")
  (foreach o *md-opn* (if (not (member (cadr o) '("M" "H" "X"))) (md:draw-open o)))
  (setq *md-step* "ve lan can")
  (foreach o *md-opn* (if (member (cadr o) '("M" "H")) (md:draw-rail o)))
  (md:log (strcat "Da ve " (itoa (length *md-proj*)) " phan dua ra, " (itoa (length *md-opn*)) " o cua/lan can."))
  (setq *md-step* "mon cao do")
  (foreach z lvl
    (if (vl-catch-all-error-p (vl-catch-all-apply 'md:COSL (list -1700 z (* 1.1 *md-k*) (md:mm->lvl z))))
      (md:COS -1700 z (* 1.1 *md-k*) (md:mm->lvl z)))
    (md:COS (+ *md-L* 1700) z (* 1.1 *md-k*) (md:mm->lvl z)))
  (setq *md-step* "dim dung")
  (md:DIMV inner 0 -1 700 0) (md:DIMV lvl 0 -1 1000 1) (md:DIMV (list *md-cs* (last lvl)) 0 -1 1300 2)
  (md:DIMV inner *md-L* 1 700 0) (md:DIMV lvl *md-L* 1 1000 1) (md:DIMV (list *md-cs* (last lvl)) *md-L* 1 1300 2)
  (setq *md-step* "dim ngang")
  (md:DIMH (list 0 offx (- *md-L* offx) *md-L*) (- *md-cs* 700) 0)
  (md:DIMH (list 0 *md-L*) (- *md-cs* 1000) 1)
  (setq *md-step* "truc, tieu de, khung")
  (md:AX axl offx (- *md-cs* 1900))
  (md:AX axr (- *md-L* offx) (- *md-cs* 1900))
  (md:TITLE (/ *md-L* 2.0) (- *md-cs* 2800) nm)
  (md:FRAME nm so)
  (setq *md-step* "luu du lieu")
  (setq dxfile (open (strcat (getvar "DWGPREFIX") "MDKT_du_lieu.lsp") "w"))
  (if dxfile
    (progn
      (princ "(setq *mdkt-du-lieu* '" dxfile)
      (prin1 (list (cons 'ten nm) (cons 'L *md-L*) (cons 'cs *md-cs*) (cons 'tang *md-flv*) (cons 'mai *md-roof*)
                   (cons 'dinh ptop) (cons 'phao-cua (list *md-mw* *md-mt*))
                   (cons 'dua-ra (mapcar '(lambda (q) (reverse (cdr (reverse q)))) *md-proj*)) (cons 'cua *md-opn*)
                   (cons 'tuong *md-walls*) (cons 'tuong-mai roofw)
                   (cons 'goc (list *md-ox* *md-oy*)))
             dxfile)
      (princ ")" dxfile)
      (close dxfile)))
  (md:log "Xong. Soat lai: sua chi tiet cua (ban tu ve), ghi chu vat lieu. Sau do chay MCKT ve mat cat.")
  (close *md-lf*) (setq *md-lf* nil)
  (setq *error* *md-old-err*)
  (princ))

;; doc lai bang phan dua ra: giu items/vface cua dong goc
(defun md:parse-proj (res nrows old scans / i typ out orig)
  (setq i 0)
  (while (< i nrows)
    (setq typ (strcase (md:trim (md:fv res (strcat "pt" (itoa i))))))
    (if (and (/= typ "") (/= typ "X"))
      (progn
        (setq orig (if (< i (length old)) (nth i old) nil))
        (setq out (cons (list (atoi (md:fv res (strcat "pf" (itoa i)))) (substr typ 1 1)
                              (md:fn res (strcat "pa" (itoa i))) (md:fn res (strcat "pb" (itoa i)))
                              (md:fn res (strcat "pd" (itoa i)))
                              (if orig (nth 5 orig) (md:fn res (strcat "pd" (itoa i))))
                              (if orig (nth 6 orig) nil))
                        out))))
    (setq i (1+ i)))
  (reverse out))

;; doc lai bang o cua
(defun md:parse-open (res nrows old / i typ out)
  (setq i 0)
  (while (< i nrows)
    (setq typ (strcase (md:trim (md:fv res (strcat "ot" (itoa i))))))
    (if (and (/= typ "") (/= (substr typ 1 1) "X"))
      (setq out (cons (list (max 1 (atoi (md:fv res (strcat "of" (itoa i))))) (substr typ 1 1)
                            (md:fn res (strcat "oa" (itoa i))) (md:fn res (strcat "ob" (itoa i)))
                            (md:fn res (strcat "oz" (itoa i))) (md:fn res (strcat "oh" (itoa i)))
                            (and (> (strlen typ) 1) (= (substr typ 2 1) "V")))
                      out)))
    (setq i (1+ i)))
  (reverse out))
(princ "\nGo MDKT de ve mat dung tu mat bang.")
(princ)
