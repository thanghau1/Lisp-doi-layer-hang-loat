;;; =====================================================================
;;;  THANG_MBMDMC.lsp  -  Bo lenh ve MAT BANG / MAT DUNG / MAT CAT
;;;  Theo Form_cad: layer G-*, dim A3-N, block ky hieu truc / Coskhac / doorname
;;;  Moi doi tuong ve ByLayer. Kich thuoc lam tron 10 mm.
;;;  Lenh bang thong so: SETUPMBMDMC  (tab Chung, Text, Dim, Layer, Block, Lenh tat, Huong dan)
;;; =====================================================================
(vl-load-com)
(setq *th:ver* "V2.9 15-12-2026")

;; ---------------------------------------------------------------------
;; DANH SACH LENH: (ma  ten-lenh-day-du  mo-ta  lenh-tat-mac-dinh)
;; ---------------------------------------------------------------------
(setq *th:cmds*
  '(("SETUP" "SETUPMBMDMC" "Bang thong so: Text, Dim, Layer, Block, Lenh tat" "STH")
    ("VLT"   "VLTTHANG"    "Ve luoi truc + ky hieu truc + dim truc"          "LTT")
    ("VCOT"  "VCOTTHANG"   "Chen cot tai giao truc hoac diem chon"           "COTT")
    ("VT"    "VTTHANG"     "Ve tuong: tu noi goc, tu tru cot, tu hatch"      "TGT")
    ("CD"    "CDTHANG"     "Cua di: cat lo tuong + canh cua + ky hieu"       "CDT")
    ("CS"    "CSTHANG"     "Cua so: cat lo tuong + kinh + ky hieu"           "CST")
    ("DT"    "DTTHANG"     "Dim mat bang 3 lop: chi tiet, truc, tong"        "DTT")
    ("CAO"   "CAOTHANG"    "Cao do mat bang / mat dung (block Coskhac)"      "CDOT")
    ("VMD"   "VMDTHANG"    "Ve mat dung tu cac mat bang tang"                "MDT")
    ("VMC"   "VMCTHANG"    "Ve mat cat theo duong cat tren mat bang"      "MCT")
    ("VMM"   "VMMTHANG"    "Ve mat bang mai (ban V3)"                        "MMT")
    ("VCT"   "VCTTHANG"    "Ve cau thang (ban V3)"                           "CTT")))

;; ---------------------------------------------------------------------
;; THONG SO MAC DINH (chieu dai ky hieu/dim/text tinh o ti le 1:100, tu nhan theo ti le)
;; ---------------------------------------------------------------------
(defun th:defaults ()
  (append
    (list
      '("SCALE" . 100.0)
      '("TUONG_T" . 220.0) '("COT_B" . 220.0) '("COT_H" . 220.0)
      '("CUA_DI_W" . 900.0) '("CUA_DI_H" . 2200.0)
      '("CUA_SO_W" . 1200.0) '("CUA_SO_H" . 1400.0) '("CUA_SO_BE" . 900.0)
      '("CUA_TAG" . 1.0) '("CUA_POS" . "Mep") '("CUA_MEP" . 110.0)
      '("GRID_X" . "3600,2*3900") '("GRID_Y" . "4200") '("GRID_X0" . "1") '("GRID_Y0" . "A")
      '("FILE_MAU" . "Form_cad.dwg")
      ;; Text
      '("TXT_LAY" . "G-Text")
      '("TXT_STY_TD" . "Thang - Tieu De") '("TXT_H_TD" . 400.0)
      '("TXT_STY_TH" . "Thang - Tieu De") '("TXT_H_TH" . 220.0)
      '("TXT_STY_GC" . "Thang - Ghi chu") '("TXT_H_GC" . 220.0)
      ;; Dim
      '("DIM_LAY" . "G-Dim") '("DIM_PRE" . "A3-")
      '("DIM_OFF" . 1400.0) '("DIM_STEP" . 500.0) '("DIM_GAP" . 500.0) '("DIM_EXT" . 300.0)
      '("DIM_SIDE" . "4") '("DIM_MEP" . 1.0) '("MEP_NGOAI" . 110.0)
      ;; Layer
      '("LAY_TIM" . "G-Tim") '("TIM_LTS" . 0.25)
      '("LAY_TUONG" . "G-Cat") '("LAY_COT" . "G-Betong") '("LAY_HATCH" . "G-Hatch")
      '("HATCH_TUONG" . "ANSI31") '("HATCH_SP" . 31.25) '("HATCH_COT" . "SOLID")
      '("LAY_CUA" . "G-Cua") '("LAY_KINH" . "G-Kinh") '("LAY_THAY" . "G-Thay")
      '("LAY_MANH" . "G-Manh") '("LAY_KHUAT" . "G-Khuat") '("LAY_NHO" . "G-Nho")
      '("LAY_KYHIEU" . "G-Thay") '("LAY_CAODO" . "G-Text")
      ;; Block
      '("BLK_TRUC" . "ky hieu truc") '("ATT_TRUC" . "1") '("SC_TRUC" . 1.25)
      '("BLK_COS" . "Coskhac") '("ATT_COS" . "+24.000") '("SC_COS" . 1.1)
      '("VIS_COS_MB" . "Mat bang") '("VIS_COS_MD" . "Mat dung, Mat cat")
      '("BLK_CUA" . "doorname") '("SC_CUA" . 1.1)
      '("BLK_CD1" . "CD1C_THANG") '("BLK_CD2" . "CD2C_THANG") '("BLK_CD4" . "CD4C_THANG")
      '("COS_WF" . 0.8)
      ;; Mat dung
      '("MD_TANG" . "3900,3600") '("MD_NEN" . 450.0) '("MD_MAI" . "Bang") '("MD_TUONGMAI" . 900.0)
      '("MD_MAI_H" . 2300.0) '("MD_MAI_DUA" . 500.0) '("MD_DAM" . 400.0) '("MD_LANCAN" . 1100.0)
      '("MD_PHAO" . 0.0) '("MD_PHAO_DAY" . 20.0) '("MD_BAND" . 500.0)
      '("MD_LOGGIA" . 2500.0) '("MD_BANCONG" . 2500.0) '("MD_SAN_BC" . 150.0)
      '("CUA_CHINH_H" . 2800.0) '("MC_SAN" . 120.0) '("MC_TUONG_MAX" . 350.0) '("MC_DAT" . 850.0) '("MC_TEN" . "1")
      '("HATCH_BT" . "CHAU-01") '("HATCH_LOT" . "CATTHO") '("HATCH_DAT" . "HOUND") '("BLK_MONG" . "mb gm"))
    (mapcar '(lambda (c) (cons (strcat "AL_" (car c)) (cadddr c))) *th:cmds*)))

;; ---------------------------------------------------------------------
;; CAC TAB CUA BANG SETUP: (ma ten (key nhan kieu) ...)  kieu: n so, s chu, lay layer, sty text style, blk block
;; ---------------------------------------------------------------------
(defun th:tabs ()
  (list
    (list "chung" "Chung"
      '(("SCALE" "Ti le ban ve 1:N (vd 100, 60, 50)" n)
        ("TUONG_T" "Day tuong mac dinh (mm)" n)
        ("COT_B" "Cot: canh b (mm)" n) ("COT_H" "Cot: canh h (mm)" n)
        ("CUA_DI_W" "Cua di: rong mac dinh (mm)" n) ("CUA_DI_H" "Cua di: cao (mm)" n)
        ("CUA_SO_W" "Cua so: rong mac dinh (mm)" n) ("CUA_SO_H" "Cua so: cao (mm)" n)
        ("CUA_SO_BE" "Cua so: cao be cua (mm)" n)
        ("CUA_MEP" "Cua: cach mep tuong mac dinh (mm)" n)
        ("CUA_TAG" "Ghi ky hieu cua D1, S1 (1 = co, 0 = khong)" n)
        ("FILE_MAU" "File mau de nap block (Form_cad.dwg)" s)))
    (list "text" "Text"
      '(("TXT_LAY" "Layer chu" lay)
        ("TXT_STY_TD" "Kieu chu TIEU DE" sty) ("TXT_H_TD" "Co chu tieu de (o 1:100)" n)
        ("TXT_STY_TH" "Kieu chu THUONG" sty) ("TXT_H_TH" "Co chu thuong (o 1:100)" n)
        ("TXT_STY_GC" "Kieu chu TRICH DAN / GHI CHU" sty) ("TXT_H_GC" "Co chu ghi chu (o 1:100)" n)))
    (list "dim" "Dim"
      '(("DIM_LAY" "Layer dim" lay)
        ("DIM_PRE" "Tien to dimstyle (A3- => A3-100, A3-60...)" s)
        ("DIM_OFF" "Lop dim 1 cach mep cong trinh (o 1:100)" n)
        ("DIM_STEP" "Khoang cach giua cac lop dim (o 1:100)" n)
        ("DIM_GAP" "Lop dim ngoai cung -> bong truc (o 1:100)" n)
        ("DIM_EXT" "Chan dim dai them vao trong (o 1:100)" n)
        ("DIM_SIDE" "Phia dim / bong truc: 4 = ca 4 phia, 2 = duoi + trai" s)
        ("DIM_MEP" "Luoi truc: dim ra mep tuong ngoai (1 = co, 0 = khong)" n)
        ("MEP_NGOAI" "Khoang tim truc -> mep tuong ngoai (mm)" n)))
    (list "layer" "Layer"
      '(("LAY_TIM" "Truc" lay) ("TIM_LTS" "He so ti le net truc (x N / LTSCALE)" n)
        ("LAY_TUONG" "Tuong cat" lay) ("LAY_COT" "Cot / be tong" lay)
        ("LAY_HATCH" "Hatch" lay) ("HATCH_TUONG" "Mau hatch tuong" s)
        ("HATCH_SP" "Khoang cach net hatch tuong (o 1:100)" n) ("HATCH_COT" "Mau hatch cot" s)
        ("LAY_CUA" "Canh cua" lay) ("LAY_KINH" "Kinh" lay) ("LAY_THAY" "Net thay" lay)
        ("LAY_MANH" "Net manh" lay) ("LAY_KHUAT" "Net khuat" lay) ("LAY_NHO" "Net nho (cua so nhin thay)" lay)
        ("LAY_KYHIEU" "Bong truc / ky hieu" lay) ("LAY_CAODO" "Cao do" lay)))
    (list "block" "Block"
      '(("BLK_TRUC" "Block bong truc" blk) ("ATT_TRUC" "Thuoc tinh ten truc" s)
        ("SC_TRUC" "He so bong truc (x N/100)" n)
        ("BLK_COS" "Block cao do (dong)" blk) ("ATT_COS" "Thuoc tinh cao do" s)
        ("SC_COS" "He so cao do (x N/100)" n) ("COS_WF" "Do rong chu cao do (width factor)" n)
        ("VIS_COS_MB" "Trang thai hien: mat bang" s) ("VIS_COS_MD" "Trang thai hien: mat dung / mat cat" s)
        ("BLK_CUA" "Block ky hieu cua" blk) ("SC_CUA" "He so ky hieu cua (x N/100)" n)
        ("BLK_CD1" "Block cua di 1 canh" blk) ("BLK_CD2" "Block cua di 2 canh" blk) ("BLK_CD4" "Block cua di 4 canh" blk)
        ("BLK_MONG" "Block mong tuong (mat cat)" blk)))
    (list "md" "Mat dung"
      '(("SCALE" "Ti le ban ve 1:N (vd 60)" n)
        ("MD_TANG" "Chieu cao cac tang tu duoi len (vd 3900,3600)" s)
        ("MD_NEN" "Cot san / via he thap hon +-0.000 (mm)" n)
        ("MD_MAI" "Mai: Bang / Hoi / Khong" s)
        ("MD_TUONGMAI" "Mai bang: cao tuong chan mai (mm)" n)
        ("MD_MAI_H" "Mai hoi: cao dinh mai (mm)" n) ("MD_MAI_DUA" "Mai hoi: dua ra 2 ben (mm)" n)
        ("MD_DAM" "Cao dam tren lo gia / lo mo (mm)" n)
        ("MD_LANCAN" "Cao lan can lo gia (mm, 0 = khong)" n)
        ("MD_PHAO" "Phao cua: be rong (mm, 0 = khong)" n) ("MD_PHAO_DAY" "Phao cua: day dap (mm)" n)
        ("MD_BAND" "Do sau dai tuong mat tien khi do lo (mm)" n)
        ("MD_LOGGIA" "Lo gia: tuong lui toi da (mm, sau hon = lo mo thuong)" n)
        ("MD_BANCONG" "Ban cong: do vuon toi da tinh tu mat tuong (mm)" n)
        ("MD_SAN_BC" "Ban cong: day san / nep san (mm)" n)
        ("CUA_DI_H" "Cua di khong co ky hieu: cao (mm)" n)
        ("CUA_SO_BE" "Cua so khong co ky hieu: cao be (mm)" n) ("CUA_SO_H" "Cua so khong co ky hieu: cao (mm)" n)))
    (list "mc" "Mat cat"
      '(("SCALE" "Ti le ban ve 1:N (vd 60)" n)
        ("MC_TEN" "Ten mat cat (vd 1 -> MAT CAT 1-1)" s)
        ("MD_TANG" "Chieu cao cac tang tu duoi len (giong mat dung)" s)
        ("MD_NEN" "Cot san / via he thap hon +-0.000 (mm)" n)
        ("MD_MAI" "Mai: Bang / Hoi / Khong" s)
        ("MD_TUONGMAI" "Mai bang: cao tuong chan mai (mm)" n)
        ("MD_DAM" "Cao dam (mm)" n) ("MC_SAN" "Day san BTCT (mm)" n)
        ("CUA_DI_H" "Cua di: cao (mm)" n) ("CUA_CHINH_H" "Cua di chinh (rong >= 1800): cao (mm)" n)
        ("CUA_SO_BE" "Cua so: cao be (mm)" n) ("CUA_SO_H" "Cua so: cao (mm)" n)
        ("MC_DAT" "Day lop dat / mong ve duoi +-0.000 (mm)" n)
        ("HATCH_BT" "Mau hatch be tong (dam, san)" s) ("HATCH_LOT" "Mau hatch lop lot nen" s)
        ("HATCH_DAT" "Mau hatch dat" s)
        ("MC_TUONG_MAX" "Tuong day toi da khi ghep 2 net (mm)" n)))
    (list "tat" "Lenh tat"
      (mapcar '(lambda (c) (list (strcat "AL_" (car c)) (strcat (cadr c) " - " (caddr c)) 's)) *th:cmds*))
    (list "hd" "Huong dan" nil)))

;; ---------------------------------------------------------------------
;; LUU / DOC THONG SO (file trong %APPDATA%, dung chung moi ban ve)
;; ---------------------------------------------------------------------
(defun th:cfgfile ( / d)
  (setq d (getenv "APPDATA"))
  (if (not d) (setq d (getvar "TEMPPREFIX")))
  (if (/= (substr d (strlen d)) "\\") (setq d (strcat d "\\")))
  (strcat d "THANG_MBMDMC.cfg"))

(defun th:load ( / f l p r def)
  (setq def (th:defaults) r def)
  (if (and (findfile (th:cfgfile)) (setq f (open (th:cfgfile) "r")))
    (progn
      (while (setq l (read-line f))
        (setq p (vl-catch-all-apply 'read (list l)))
        (if (and (not (vl-catch-all-error-p p)) (listp p) (assoc (car p) r)
                 (= (type (cdr p)) (type (cdr (assoc (car p) def)))))
          (setq r (subst p (assoc (car p) r) r))))
      (close f)))
  (setq *th:cfg* r))

(defun th:save ( / f)
  (if (setq f (open (th:cfgfile) "w"))
    (progn (foreach p *th:cfg* (prin1 p f) (write-line "" f)) (close f) T)
    (progn (princ (strcat "\nKhong ghi duoc " (th:cfgfile))) nil)))

(defun th:get (k) (cdr (assoc k *th:cfg*)))
(defun th:set (k v) (setq *th:cfg* (subst (cons k v) (assoc k *th:cfg*) *th:cfg*)) v)

;; ---------------------------------------------------------------------
;; TIEN ICH CHUNG
;; ---------------------------------------------------------------------
(defun th:doc () (vla-get-ActiveDocument (vlax-get-acad-object)))
(defun th:ms () (vla-get-ModelSpace (th:doc)))
(defun th:k () (/ (th:get "SCALE") 100.0))
(defun th:r10 (v) (* 10.0 (fix (+ (/ v 10.0) (if (minusp v) -0.5 0.5)))))
(defun th:p3 (p) (list (float (car p)) (float (cadr p)) 0.0))
(defun th:vp (p) (vlax-3d-point (th:p3 p)))
(defun th:add (a b) (list (+ (car a) (car b)) (+ (cadr a) (cadr b))))
(defun th:sub (a b) (list (- (car a) (car b)) (- (cadr a) (cadr b))))
(defun th:mul (a s) (list (* (car a) s) (* (cadr a) s)))
(defun th:dot (a b) (+ (* (car a) (car b)) (* (cadr a) (cadr b))))
(defun th:dir (a) (list (cos a) (sin a)))
(defun th:sgn (x) (if (minusp x) -1.0 1.0))

(defun th:init ()
  (if (not *th:cfg*) (th:load))
  (if (not (tblsearch "APPID" "THANG")) (regapp "THANG"))
  (th:dimstyle)
  T)

;; Layer: tao neu chua co (khong doi mau layer da co)
(defun th:lay (k / n)
  (setq n (th:get k))
  (if (not (tblsearch "LAYER" n))
    (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord") '(100 . "AcDbLayerTableRecord")
                   (cons 2 n) '(70 . 0) '(62 . 7) '(6 . "Continuous"))))
  n)

(defun th:dimstyle ( / n)
  (setq n (strcat (th:get "DIM_PRE") (itoa (fix (+ 0.5 (th:get "SCALE"))))))
  (if (tblsearch "DIMSTYLE" n)
    (vl-catch-all-apply 'vla-put-ActiveDimStyle (list (th:doc) (vla-Item (vla-get-DimStyles (th:doc)) n)))
    (princ (strcat "\n[THANG] Chua co dimstyle " n " -> dung dimstyle hien hanh.")))
  n)

(defun th:line (p1 p2 lay)
  (entmakex (list '(0 . "LINE") (cons 8 lay) (cons 10 (th:p3 p1)) (cons 11 (th:p3 p2)))))

(defun th:pl (pts closed lay)
  (entmakex (append (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 lay)
                          '(100 . "AcDbPolyline") (cons 90 (length pts)) (cons 70 (if closed 1 0)))
                    (mapcar '(lambda (p) (list 10 (float (car p)) (float (cadr p)))) pts))))

(defun th:arc (c r a1 a2 lay)
  (entmakex (list '(0 . "ARC") (cons 8 lay) (cons 10 (th:p3 c)) (cons 40 (float r))
                  (cons 50 a1) (cons 51 a2))))

;; Text: hkey = "TXT_H_TH"..., stykey = "TXT_STY_TH"..., can giua
(defun th:text (p s hkey stykey / sty)
  (setq sty (th:get stykey))
  (entmakex (list '(0 . "TEXT") (cons 8 (th:lay "TXT_LAY")) (cons 10 (th:p3 p)) (cons 11 (th:p3 p))
                  (cons 40 (* (th:k) (th:get hkey))) (cons 1 s)
                  (cons 7 (if (tblsearch "STYLE" sty) sty "Standard")) '(72 . 1) '(73 . 2))))

;; Bounding box -> ((xmin ymin) (xmax ymax))
(defun th:bbox (e / mn mx r)
  (setq r (vl-catch-all-apply 'vla-GetBoundingBox (list (vlax-ename->vla-object e) 'mn 'mx)))
  (if (not (vl-catch-all-error-p r))
    (list (vlax-safearray->list mn) (vlax-safearray->list mx))))

(defun th:boxhit (b1 b2 tol)
  (and b1 b2
       (<= (- (caar b1) tol) (caadr b2)) (<= (- (caar b2) tol) (caadr b1))
       (<= (- (cadar b1) tol) (cadadr b2)) (<= (- (cadar b2) tol) (cadadr b1))))

;; Lay tat ca doi tuong theo bo loc (khong phu thuoc man hinh) -> list ename
(defun th:ssx (flt / ss i r)
  (if (setq ss (ssget "_X" flt))
    (progn (setq i 0) (repeat (sslength ss) (setq r (cons (ssname ss i) r) i (1+ i)))))
  r)

(defun th:sslist (ss / i r)
  (if ss (progn (setq i 0) (repeat (sslength ss) (setq r (cons (ssname ss i) r) i (1+ i)))))
  r)

;; Dinh LWPOLYLINE -> list (x y)
(defun th:plpts (e)
  (mapcar '(lambda (x) (list (cadr x) (caddr x))) (vl-remove-if-not '(lambda (x) (= (car x) 10)) (entget e))))

(defun th:inpoly (p pts / n i j a b in)
  (setq n (length pts) i 0 j (1- n) in nil)
  (while (< i n)
    (setq a (nth i pts) b (nth j pts))
    (if (and (/= (> (cadr a) (cadr p)) (> (cadr b) (cadr p)))
             (< (car p) (+ (car a) (/ (* (- (car b) (car a)) (- (cadr p) (cadr a))) (- (cadr b) (cadr a))))))
      (setq in (not in)))
    (setq j i i (1+ i)))
  in)

(defun th:segdist (p a b / d l2 u q)
  (setq d (th:sub b a) l2 (th:dot d d))
  (setq u (if (> l2 0) (/ (th:dot (th:sub p a) d) l2) 0.0))
  (setq u (max 0.0 (min 1.0 u)) q (th:add a (th:mul d u)))
  (distance (list (car p) (cadr p)) q))

;; Loai trung trong danh sach so da sap xep
(defun th:uniq (l tol / r)
  (foreach v (vl-sort l '<) (if (or (null r) (> (- v (car r)) tol)) (setq r (cons v r))))
  (reverse r))

;; Giao diem doan p1-p2 voi danh sach ename -> list diem
(defun th:hits (ents p1 p2 / ln r pts)
  (setq ln (vla-AddLine (th:ms) (th:vp p1) (th:vp p2)))
  (foreach e ents
    (setq pts (vl-catch-all-apply 'vlax-invoke (list ln 'IntersectWith (vlax-ename->vla-object e) acExtendNone)))
    (if (and pts (not (vl-catch-all-error-p pts)))
      (while pts (setq r (cons (list (car pts) (cadr pts)) r) pts (cdddr pts)))))
  (vla-Delete ln)
  r)

;; Chen block; tra ve ename hoac nil
(defun th:ins (name p sc rot lay / o)
  (if (not (tblsearch "BLOCK" name)) (th:napmau-auto))
  (if (tblsearch "BLOCK" name)
    (progn
      (setq o (vla-InsertBlock (th:ms) (th:vp p) name (float sc) (float sc) (float sc) rot))
      (vla-put-Layer o lay)
      (vlax-vla-object->ename o))
    (progn (princ (strcat "\n[THANG] Ban ve chua co block \"" name "\". Vao SETUPMBMDMC > Block > Nap tu file mau.")) nil)))

(defun th:att (e tag val / r)
  (foreach a (vlax-invoke (vlax-ename->vla-object e) 'GetAttributes)
    (if (= (strcase (vla-get-TagString a)) (strcase tag)) (progn (vla-put-TextString a val) (setq r T))))
  r)

;; Gan thuoc tinh dong theo ten (bat dau bang pre), vd "VISIB"
(defun th:dyn (e pre val / o r)
  (setq o (vlax-ename->vla-object e))
  (if (= (vl-catch-all-apply 'vla-get-IsDynamicBlock (list o)) :vlax-true)
    (foreach d (vlax-invoke o 'GetDynamicBlockProperties)
      (if (and (not r) (wcmatch (strcase (vla-get-PropertyName d)) (strcat (strcase pre) "*")))
        (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-Value (list d (vlax-make-variant val)))))
          (setq r T)))))
  r)

(defun th:dim (p1 p2 pd rot / d)
  (setq d (vla-AddDimRotated (th:ms) (th:vp p1) (th:vp p2) (th:vp pd) rot))
  (vla-put-Layer d (th:lay "DIM_LAY"))
  d)

;; Nap block/layer/dimstyle tu file mau (Form_cad.dwg): chen ca file roi xoa, chi giu dinh nghia
(defun th:findmau ( / f)
  (setq f (th:get "FILE_MAU"))
  (or (and f (/= f "") (findfile f))
      (findfile (strcat (getvar "DWGPREFIX") (vl-filename-base f) ".dwg"))
      (findfile "Form_cad.dwg")))

(defun th:napmau (path / o nm)
  (if (and path (findfile path))
    (progn
      (princ (strcat "\n[THANG] Dang nap mau tu " path " ..."))
      (setq o (vl-catch-all-apply 'vla-InsertBlock (list (th:ms) (th:vp '(0 0)) path 1.0 1.0 1.0 0.0)))
      (if (vl-catch-all-error-p o)
        (progn (princ "\n[THANG] Khong nap duoc file mau.") nil)
        (progn
          (setq nm (vla-get-Name o))
          (vla-Delete o)
          (vl-catch-all-apply 'vla-Delete (list (vla-Item (vla-get-Blocks (th:doc)) nm)))
          (princ " xong.") T)))
    (progn (princ "\n[THANG] Khong tim thay file mau. Khai bao duong dan o SETUPMBMDMC > Chung.") nil)))

(defun th:napmau-auto ( / f)
  (if (not *th:mau-tried*)
    (progn
      (setq *th:mau-tried* T f (th:findmau))
      (if (not f)
        (progn
          (princ "\n[THANG] Ban ve chua co block mau. Chon file Form_cad.dwg (chi hoi 1 lan, lenh se nho).")
          (if (setq f (getfiled "Chon file mau Form_cad.dwg" (getvar "DWGPREFIX") "dwg" 0))
            (progn (th:set "FILE_MAU" f) (th:save)))))
      (if f (th:napmau f)))))

;; Tach chuoi
(defun th:split (s seps / r cur ch i)
  (setq cur "" i 1)
  (while (<= i (strlen s))
    (setq ch (substr s i 1))
    (if (vl-string-search ch seps)
      (progn (if (/= cur "") (setq r (cons cur r))) (setq cur ""))
      (setq cur (strcat cur ch)))
    (setq i (1+ i)))
  (if (/= cur "") (setq r (cons cur r)))
  (reverse r))

;; "3600,2*3900,4200" -> (3600 3900 3900 4200), lam tron 10
(defun th:parse-dist (s / r p n v)
  (foreach tok (th:split s ", ;")
    (if (setq p (vl-string-search "*" tok))
      (setq n (atoi (substr tok 1 p)) v (atof (substr tok (+ p 2))))
      (setq n 1 v (atof tok)))
    (repeat (max n 0) (if (> v 0) (setq r (cons (th:r10 v) r)))))
  (reverse r))

;; Ten truc ke tiep: 1->2, A->B, a->b
(defun th:nextlab (s / c)
  (cond ((= s "") "1")
        ((not (wcmatch s "*[A-Za-z]*")) (itoa (1+ (atoi s))))
        (t (setq c (ascii (substr s (strlen s))))
           (cond ((= c 90) (strcat s "A")) ((= c 122) (strcat s "a"))
                 (t (strcat (substr s 1 (1- (strlen s))) (chr (1+ c))))))))

;; Hoi so co gia tri mac dinh, tra ve so (lam tron 10 neu r10)
(defun th:askn (msg k r10 / v)
  (setq v (getreal (strcat msg " <" (rtos (th:get k) 2 0) ">: ")))
  (if v (th:set k (if r10 (th:r10 v) (float v))) (th:get k)))

(defun th:asks (msg k / v)
  (setq v (getstring T (strcat msg " <" (th:get k) ">: ")))
  (if (/= v "") (th:set k v) (th:get k)))

;; Bat loi + undo
(defun th:begin ()
  (setq *th:olderr* *error* *th:oldvars* (mapcar '(lambda (v) (cons v (getvar v))) '("CMDECHO" "OSMODE" "DIMZIN")))
  (setq *error* th:err *th:step* nil)
  (setvar "CMDECHO" 0)
  (vla-StartUndoMark (th:doc))
  (th:init))
(defun th:end ()
  (vla-EndUndoMark (th:doc))
  (foreach p *th:oldvars* (setvar (car p) (cdr p)))
  (setq *error* *th:olderr*)
  (th:save)
  (princ))
(defun th:err (msg)
  (if (not (member msg '("Function cancelled" "quit / exit abort" "console break")))
    (princ (strcat "\n[THANG] Loi: " msg (if *th:step* (strcat "  (buoc: " *th:step* ")") ""))))
  (vl-catch-all-apply 'vla-EndUndoMark (list (th:doc)))
  (foreach p *th:oldvars* (setvar (car p) (cdr p)))
  (setq *error* *th:olderr*)
  (princ))

;; =====================================================================
;; 1. VLTTHANG - LUOI TRUC
;; =====================================================================
(defun th:axisline (p1 p2 / e)
  (setq e (th:line p1 p2 (th:lay "LAY_TIM")))
  (entmod (append (entget e) (list (cons 48 (/ (* (th:get "TIM_LTS") (th:get "SCALE")) (getvar "LTSCALE"))))))
  e)

;; Bong truc tai p
(defun th:bubble (p lab / e)
  (if (setq e (th:ins (th:get "BLK_TRUC") p (* (th:get "SC_TRUC") (th:k)) 0.0 (th:lay "LAY_KYHIEU")))
    (th:att e (th:get "ATT_TRUC") lab))
  e)

;; ban kinh bong truc thuc te
(defun th:bubr () (* 344.22 (th:get "SC_TRUC") (th:k)))

;; Khoang tu mep cong trinh den duong dim lop i (1..3)
(defun th:rowv (i) (* (th:k) (+ (th:get "DIM_OFF") (* (1- i) (th:get "DIM_STEP")))))

;; Dim 1 phia. side: "D" duoi, "T" tren, "L" trai, "P" phai
;; rows: list (i  list-u) ; vref = mep ngoai cong trinh tren phia do
(defun th:dimside (side rows vref / sg hor rot v vo mk us)
  (setq sg (if (member side '("D" "L")) -1.0 1.0)
        hor (member side '("D" "T"))
        rot (if hor 0.0 (/ pi 2.0)))
  (setq mk (if hor (lambda (u v) (list u v)) (lambda (u v) (list v u))))
  (setq vo (+ vref (* sg (- (th:rowv 1) (* (th:k) (th:get "DIM_EXT"))))))
  (foreach rw rows
    (setq v (+ vref (* sg (th:rowv (car rw)))) us (cadr rw))
    (while (cadr us)
      (if (> (- (cadr us) (car us)) 1.0)
        (th:dim (mk (car us) vo) (mk (cadr us) vo) (mk (car us) v) rot))
      (setq us (cdr us)))))

(defun c:VLTTHANG ( / m xs ys p0 x0 y0 xa ya lx ly ext r all4 xmin xmax ymin ymax lab e)
  (th:begin)
  (princ (strcat "\n=== VLTTHANG - Luoi truc (ti le 1:" (rtos (th:get "SCALE") 2 0) ", doi trong SETUPMBMDMC) ==="))
  (setq xs (th:parse-dist (th:asks "\nKhoang cach truc DOC theo X (vd 3600,2*3900; 0 = 1 truc)" "GRID_X")))
  (setq ys (th:parse-dist (th:asks "\nKhoang cach truc NGANG theo Y (vd 4200,3600; 0 = 1 truc)" "GRID_Y")))
  (setq lx (th:asks "\nTen truc doc dau tien" "GRID_X0"))
  (setq ly (th:asks "\nTen truc ngang dau tien" "GRID_Y0"))
  (setq m (getreal (strcat "\nDim ra mep tuong ngoai: khoang tim -> mep (0 = khong) <"
                           (if (= (th:get "DIM_MEP") 1.0) (rtos (th:get "MEP_NGOAI") 2 0) "0") ">: ")))
  (if m (if (> m 0) (progn (th:set "DIM_MEP" 1.0) (th:set "MEP_NGOAI" (th:r10 m))) (th:set "DIM_MEP" 0.0)))
  (setq m (if (= (th:get "DIM_MEP") 1.0) (th:get "MEP_NGOAI") 0.0))
  (if (setq p0 (getpoint "\nDiem goc (giao truc doc dau va truc ngang dau, goc duoi-trai): "))
    (progn
      (setq p0 (trans p0 1 0) x0 (car p0) y0 (cadr p0))
      (setq xa (list x0)) (foreach d xs (setq xa (cons (+ (car xa) d) xa))) (setq xa (reverse xa))
      (setq ya (list y0)) (foreach d ys (setq ya (cons (+ (car ya) d) ya))) (setq ya (reverse ya))
      (setq xmin (car xa) xmax (last xa) ymin (car ya) ymax (last ya))
      (setq all4 (= (th:get "DIM_SIDE") "4"))
      (setq ext (+ m (th:rowv 3) (* (th:k) (th:get "DIM_GAP"))) r (th:bubr))
      ;; truc doc
      (setq lab lx)
      (foreach x xa
        (th:axisline (list x (- ymin ext)) (list x (+ ymax (if all4 ext (* 1000 (th:k))))))
        (th:bubble (list x (- ymin ext r)) lab)
        (if all4 (th:bubble (list x (+ ymax ext r)) lab))
        (setq lab (th:nextlab lab)))
      ;; truc ngang
      (setq lab ly)
      (foreach y ya
        (th:axisline (list (- xmin ext) y) (list (+ xmax (if all4 ext (* 1000 (th:k)))) y))
        (th:bubble (list (- xmin ext r) y) lab)
        (if all4 (th:bubble (list (+ xmax ext r) y) lab))
        (setq lab (th:nextlab lab)))
      ;; dim lop 2 (truc) + lop 3 (tong)
      (foreach sd (if all4 '("D" "T" "L" "P") '("D" "L"))
        (setq e (if (member sd '("D" "T")) xa ya))
        (if (> m 0) (setq e (append (list (- (car e) m)) e (list (+ (last e) m)))))
        (th:dimside sd (list (list 2 e) (list 3 (if (> (length e) 2) (list (car e) (last e)))))
                    (cond ((= sd "D") (- ymin m)) ((= sd "T") (+ ymax m)) ((= sd "L") (- xmin m)) (t (+ xmax m)))))
      (princ (strcat "\n-> Xong " (itoa (length xa)) " truc doc, " (itoa (length ya)) " truc ngang. Lop dim 1 (chi tiet) de trong cho lenh DTTHANG."))))
  (th:end))

;; =====================================================================
;; 2. VCOTTHANG - COT
;; =====================================================================
(defun th:col (c b h / e hh)
  (setq e (th:pl (list (list (- (car c) (/ b 2.0)) (- (cadr c) (/ h 2.0))) (list (+ (car c) (/ b 2.0)) (- (cadr c) (/ h 2.0)))
                       (list (+ (car c) (/ b 2.0)) (+ (cadr c) (/ h 2.0))) (list (- (car c) (/ b 2.0)) (+ (cadr c) (/ h 2.0))))
                 T (th:lay "LAY_COT")))
  (th:hatch (list e) (th:get "HATCH_COT") nil)
  e)

;; Giao diem cac duong truc (LINE) -> list diem
(defun th:axis-inters (lines / r d1 d2 p)
  (foreach a lines
    (foreach b (cdr (member a lines))
      (setq d1 (entget a) d2 (entget b))
      (if (setq p (inters (cdr (assoc 10 d1)) (cdr (assoc 11 d1)) (cdr (assoc 10 d2)) (cdr (assoc 11 d2)) T))
        (if (not (vl-some '(lambda (q) (< (distance (list (car p) (cadr p)) q) 5.0)) r))
          (setq r (cons (list (car p) (cadr p)) r))))))
  r)

(defun th:sel-axes (msg / ss)
  (princ msg)
  (setq ss (ssget (list '(0 . "LINE") (cons 8 (th:get "LAY_TIM")))))
  (th:sslist ss))

(defun c:VCOTTHANG ( / s lst b h md p n)
  (th:begin)
  (princ "\n=== VCOTTHANG - Chen cot ===")
  (setq s (getstring (strcat "\nKich thuoc cot bxh <" (rtos (th:get "COT_B") 2 0) "x" (rtos (th:get "COT_H") 2 0) ">: ")))
  (if (/= s "")
    (progn (setq lst (th:split (strcase s) "Xx*"))
           (th:set "COT_B" (th:r10 (atof (car lst))))
           (th:set "COT_H" (th:r10 (atof (if (cadr lst) (cadr lst) (car lst)))))))
  (setq b (th:get "COT_B") h (th:get "COT_H") n 0)
  (princ "\n  Truc = cot tai moi giao diem truc da chon; Diem = chon tung tam cot.")
  (initget "Truc Diem")
  (setq md (getkword "\nVi tri cot [Truc/Diem] <Truc>: "))
  (if (= md "Diem")
    (while (setq p (getpoint "\nTam cot (Enter = xong): "))
      (th:col (trans p 1 0) b h) (setq n (1+ n)))
    (foreach p (th:axis-inters (th:sel-axes "\nQuet chon cac duong truc:"))
      (th:col p b h) (setq n (1+ n))))
  (princ (strcat "\n-> Da chen " (itoa n) " cot " (rtos b 2 0) "x" (rtos h 2 0) "."))
  (th:end))

;; =====================================================================
;; 3. HE TUONG (region: hop, tru cot, cat lo cua) + HATCH
;; =====================================================================
;; Hatch nhieu vong: (outer inner1 inner2...) ; pat ; fit = T -> chinh khoang net theo HATCH_SP
(defun th:hatch (loops pat fit / h cur)
  (setq h (vla-AddHatch (th:ms) acHatchPatternTypePreDefined pat :vlax-true))
  (vlax-invoke h 'AppendOuterLoop (list (vlax-ename->vla-object (car loops))))
  (foreach i (cdr loops) (vlax-invoke h 'AppendInnerLoop (list (vlax-ename->vla-object i))))
  (if (/= (strcase pat) "SOLID") (vla-put-PatternScale h (* 25.0 (th:k))))
  (vla-put-Layer h (th:lay "LAY_HATCH"))
  (vla-Evaluate h)
  (if (and fit (/= (strcase pat) "SOLID"))
    (progn
      (setq cur (entget (vlax-vla-object->ename h)))
      (if (assoc 45 cur)
        (setq cur (distance '(0.0 0.0) (list (cdr (assoc 45 cur)) (cdr (assoc 46 cur)))))
        (setq cur nil))
      (if (and cur (> cur 0.0))
        (progn (vla-put-PatternScale h (* (vla-get-PatternScale h) (/ (* (th:get "HATCH_SP") (th:k)) cur)))
               (vla-Evaluate h)))))
  (vlax-vla-object->ename h))

(defun th:tag-wall (e hh)
  (entmod (append (entget e) (list (list -3 (list "THANG" (cons 1000 "TUONG") (cons 1000 hh)))))))

(defun th:wall-hatch-of (e / x)
  (setq x (cdr (assoc -3 (entget e '("THANG")))))
  (if x (cdr (nth 2 (car x)))))

;; Xoa tuong cu (va hatch cua no)
(defun th:del-walls (ents / h he done)
  (foreach e ents
    (if (and (setq h (th:wall-hatch-of e)) (not (member h done)) (setq he (handent h)) (entget he))
      (progn (entdel he) (setq done (cons h done))))
    (if (entget e) (entdel e))))

;; Region tu polyline
(defun th:region (e / r)
  (setq r (vl-catch-all-apply 'vlax-invoke (list (th:ms) 'AddRegion (list (vlax-ename->vla-object e)))))
  (if (vl-catch-all-error-p r) nil (car r)))

;; Noi doan thang thanh vong kin
(defun th:chain (segs / loops s pts st en f)
  (while segs
    (setq s (car segs) segs (cdr segs) st (car s) en (cadr s) pts (list st en))
    (while (and (not (equal en st 0.5))
                (setq f (vl-some '(lambda (g) (if (or (equal (car g) en 0.5) (equal (cadr g) en 0.5)) g)) segs)))
      (setq segs (vl-remove f segs)
            en (if (equal (car f) en 0.5) (cadr f) (car f))
            pts (append pts (list en))))
    (if (equal en st 0.5) (setq pts (reverse (cdr (reverse pts)))))
    (if (> (length pts) 2) (setq loops (cons pts loops))))
  loops)

(defun th:simplify (pts / n i p0 p1 p2 r)
  (setq n (length pts) i 0)
  (repeat n
    (setq p0 (nth (rem (+ i n -1) n) pts) p1 (nth i pts) p2 (nth (rem (1+ i) n) pts))
    (if (> (abs (- (* (- (car p1) (car p0)) (- (cadr p2) (cadr p1)))
                   (* (- (cadr p1) (cadr p0)) (- (car p2) (car p1))))) 1.0)
      (setq r (cons p1 r)))
    (setq i (1+ i)))
  (reverse r))

;; Region -> polyline tuong (G-Cat) + hatch, gan xdata
(defun th:rebuild (reg / todo o objs segs pls info ins hh sp ep)
  (setq todo (list reg))
  (while todo
    (setq o (car todo) todo (cdr todo) objs (vlax-invoke o 'Explode))
    (vla-Delete o)
    (foreach x objs
      (cond ((= (vla-get-ObjectName x) "AcDbRegion") (setq todo (cons x todo)))
            (t (setq sp (vlax-curve-getStartPoint x) ep (vlax-curve-getEndPoint x))
               (setq segs (cons (list (list (car sp) (cadr sp)) (list (car ep) (cadr ep))) segs))
               (vla-Delete x)))))
  (foreach lp (th:chain segs)
    (setq lp (th:simplify lp))
    (if (> (length lp) 2) (setq pls (cons (th:pl lp T (th:lay "LAY_TUONG")) pls))))
  (setq info (mapcar '(lambda (e) (cons e (th:plpts e))) pls))
  (foreach i info
    (if (not (vl-some '(lambda (j) (and (not (eq (car i) (car j))) (th:inpoly (cadr i) (cdr j)))) info))
      (progn
        (setq ins nil)
        (foreach j info
          (if (and (not (eq (car i) (car j))) (th:inpoly (cadr j) (cdr i)))
            (setq ins (cons (car j) ins))))
        (setq hh (cdr (assoc 5 (entget (th:hatch (cons (car i) ins) (th:get "HATCH_TUONG") T)))))
        (foreach e (cons (car i) ins) (th:tag-wall e hh)))))
  pls)

;; Tuong cu (polyline kin layer tuong) cham vao hop b
(defun th:old-walls (b / r)
  (foreach e (th:ssx (list '(0 . "LWPOLYLINE") (cons 8 (th:get "LAY_TUONG")) '(-4 . "&") '(70 . 1)))
    (if (th:boxhit (th:bbox e) b 5.0) (setq r (cons e r))))
  r)

(defun th:cols-in (b / r)
  (foreach e (th:ssx (list '(0 . "LWPOLYLINE") (cons 8 (th:get "LAY_COT")) '(-4 . "&") '(70 . 1)))
    (if (th:boxhit (th:bbox e) b 5.0) (setq r (cons e r))))
  r)

;; ws = list (p1 p2 t) theo tim tuong. MOI DOAN TUONG LA 1 KHOI RIENG + 1 HATCH RIENG:
;; doan moi = hinh chu nhat (keo dai t/2 o dau cham tuong khac) TRU tuong da co + tru cot.
(defun th:build-walls (ws / w a b ea eb ang dv tmp reg box olds cr pts n)
  (setq n 0)
  (foreach w ws
    (setq a (car w) b (cadr w) ang (angle a b) ea 0.0 eb 0.0)
    (foreach v ws
      (if (not (eq v w))
        (progn
          (if (< (th:segdist a (car v) (cadr v)) 1.0) (setq ea (max ea (/ (caddr v) 2.0))))
          (if (< (th:segdist b (car v) (cadr v)) 1.0) (setq eb (max eb (/ (caddr v) 2.0)))))))
    (setq a (polar a (+ ang pi) ea) b (polar b ang eb) dv (th:mul (th:dir (+ ang (/ pi 2))) (/ (caddr w) 2.0)))
    (setq pts (list (th:add a dv) (th:add b dv) (th:sub b dv) (th:sub a dv)))
    (setq tmp (th:pl pts T (th:lay "LAY_TUONG")) reg (th:region tmp))
    (entdel tmp)
    (if reg
      (progn
        (setq box (list (list (apply 'min (mapcar 'car pts)) (apply 'min (mapcar 'cadr pts)))
                        (list (apply 'max (mapcar 'car pts)) (apply 'max (mapcar 'cadr pts)))))
        (foreach e (append (th:old-walls box) (th:cols-in box))
          (if (setq cr (th:region e)) (vla-Boolean reg acSubtraction cr)))
        (if (> (vla-get-Area reg) 1.0)
          (progn (th:rebuild reg) (setq n (1+ n)))
          (vla-Delete reg)))))
  n)

;; Cat lo chu nhat (4 diem): tung khoi tuong bi cat duoc dung lai rieng, hatch rieng
(defun th:cut-opening (pts / tmp hole box olds reg cr ok)
  (setq box (list (list (apply 'min (mapcar 'car pts)) (apply 'min (mapcar 'cadr pts)))
                  (list (apply 'max (mapcar 'car pts)) (apply 'max (mapcar 'cadr pts)))))
  (foreach e (th:old-walls box)
    (setq tmp (th:pl pts T (th:lay "LAY_TUONG")) hole (th:region tmp))
    (entdel tmp)
    (if (and hole (setq reg (th:region e)))
      (progn
        (vla-Boolean reg acSubtraction hole)
        (th:del-walls (list e))
        (if (> (vla-get-Area reg) 1.0) (th:rebuild reg) (vla-Delete reg))
        (setq ok T))
      (if hole (vla-Delete hole))))
  ok)

(defun c:VTTHANG ( / t0 md ws p1 p2 pst lines d pts ang ord)
  (th:begin)
  (princ "\n=== VTTHANG - Ve tuong (tu noi goc, tru cot, hatch) ===")
  (setq t0 (th:askn "\nDay tuong (mm)" "TUONG_T" T))
  (princ "\n  Diem = chon lien tiep cac diem tim tuong; Truc = chon duong truc de xay tuong.")
  (initget "Diem Truc")
  (setq md (getkword "\nCach ve [Diem/Truc] <Diem>: "))
  (if (= md "Truc")
    (progn
      (setq lines (th:sel-axes "\nQuet chon cac duong truc can xay tuong:"))
      (foreach a lines
        (setq d (entget a) pts nil)
        (foreach b lines
          (if (not (eq a b))
            (progn (setq p1 (inters (cdr (assoc 10 d)) (cdr (assoc 11 d)) (cdr (assoc 10 (entget b))) (cdr (assoc 11 (entget b))) T))
                   (if p1 (setq pts (cons (list (car p1) (cadr p1)) pts))))))
        (if (>= (length pts) 2)
          (progn
            (setq ang (angle (cdr (assoc 10 d)) (cdr (assoc 11 d))))
            (setq ord (vl-sort pts '(lambda (u v) (< (th:dot u (th:dir ang)) (th:dot v (th:dir ang))))))
            (setq ws (cons (list (car ord) (last ord) t0) ws))))))
    (progn
      (setq pst (getpoint "\nDiem dau tim tuong: "))
      (if pst (setq pst (trans pst 1 0) p1 pst))
      (while (and p1
                  (progn (initget "Dong")
                         (setq p2 (getpoint (trans p1 0 1) "\nDiem tiep [Dong] (Enter = xong): "))))
        (if (= p2 "Dong")
          (progn (setq ws (cons (list p1 pst t0) ws) p1 nil))
          (progn (setq p2 (trans p2 1 0) ws (cons (list p1 p2 t0) ws) p1 p2))))))
  (if ws
    (progn (th:build-walls (mapcar '(lambda (w) (list (list (car (car w)) (cadr (car w))) (list (car (cadr w)) (cadr (cadr w))) (caddr w))) ws))
           (princ (strcat "\n-> Da ve " (itoa (length ws)) " doan tuong day " (rtos t0 2 0) ".")))
    (princ "\n-> Khong co doan tuong nao."))
  (th:end))

;; =====================================================================
;; 4. CUA DI / CUA SO
;; =====================================================================
;; Tim tuong tai p -> (c u n t) : tam lo (tren tim tuong), huong doc tuong, phap tuyen, day tuong
(defun th:wall-at (p / cands best bd e pts i a b dd u n hs ts r mid)
  (setq cands (th:old-walls (list (th:sub p '(600 600)) (th:add p '(600 600)))))
  (foreach e cands
    (setq pts (th:plpts e) i 0)
    (repeat (length pts)
      (setq a (nth i pts) b (nth (rem (1+ i) (length pts)) pts) dd (th:segdist p a b))
      (if (and (> (distance a b) 1.0) (or (null bd) (< dd bd))) (setq bd dd best (list a b)))
      (setq i (1+ i))))
  (if best
    (progn
      (setq u (th:dir (angle (car best) (cadr best))) n (list (- (cadr u)) (car u)))
      (setq hs (th:hits cands (th:sub p (th:mul n 2000.0)) (th:add p (th:mul n 2000.0))))
      (setq ts (th:uniq (mapcar '(lambda (q) (th:dot (th:sub q p) n)) hs) 1.0))
      (while (and (cadr ts) (not r))
        (setq mid (th:add p (th:mul n (/ (+ (car ts) (cadr ts)) 2.0))))
        (if (and (<= (car ts) 2.0) (>= (cadr ts) -2.0)
                 (vl-some '(lambda (e) (th:inpoly mid (th:plpts e))) cands))
          (setq r (list mid u n (- (cadr ts) (car ts)))))
        (setq ts (cdr ts)))))
  r)

(defun th:nexttag (pre / mx s)
  (setq mx 0)
  (foreach e (th:ssx (list '(0 . "INSERT") (cons 2 (strcat (th:get "BLK_CUA") ",`*U*"))))
    (if (= (strcase (vla-get-EffectiveName (vlax-ename->vla-object e))) (strcase (th:get "BLK_CUA")))
      (foreach a (vlax-invoke (vlax-ename->vla-object e) 'GetAttributes)
        (setq s (vla-get-TextString a))
        (if (and (wcmatch (strcase s) (strcat (strcase pre) "#*")) (not (wcmatch (substr s (1+ (strlen pre))) "*[~0-9]*")))
          (setq mx (max mx (atoi (substr s (1+ (strlen pre))))))))))
  (strcat pre (itoa (1+ mx))))

(defun th:fmtm (mm / s old)
  (setq old (getvar "DIMZIN")) (setvar "DIMZIN" 0)
  (setq s (cond ((< (abs mm) 1.0) "%%P0.000")
                ((> mm 0) (strcat "+" (rtos (/ mm 1000.0) 2 3)))
                (t (rtos (/ mm 1000.0) 2 3))))
  (setvar "DIMZIN" old)
  s)

;; Doi kieu chu cua moi thuoc tinh trong block (font TCVN3 khong hien dau +-)
(defun th:attsty (e wf / sty)
  (setq sty (th:get "TXT_STY_TH"))
  (foreach a (vlax-invoke (vlax-ename->vla-object e) 'GetAttributes)
    (if (tblsearch "STYLE" sty) (vla-put-StyleName a sty))
    (if wf (vla-put-ScaleFactor a wf))))

(defun th:door-tag (c n side nm w h sill / e)
  (if (and (= (th:get "CUA_TAG") 1.0)
           (setq e (th:ins (th:get "BLK_CUA") (th:add c (th:mul n (* side (+ 450.0 (* 700.0 (th:k))))))
                           (* (th:get "SC_CUA") (th:k)) 0.0 (th:lay "TXT_LAY"))))
    (progn (th:att e "D1" nm)
           (th:att e "DIMENSION" (strcat (rtos w 2 0) "x" (rtos h 2 0)))
           (th:att e "SILL" (th:fmtm sill))
           (th:attsty e nil))))

;; ---- Vi tri lo cua doc tuong: Giua doan tuong / cach Mep tuong d / Tudo (lam tron 10 tinh tu mep) ----
;; tra ve tam lo moi (tren tim tuong)
(defun th:door-pos (p c u w md d / ents ts tl tr x0 cc)
  (setq ents (append (th:old-walls (list (th:sub c '(20000 20000)) (th:add c '(20000 20000))))
                     (th:cols-in (list (th:sub c '(20000 20000)) (th:add c '(20000 20000))))))
  (setq ts (mapcar '(lambda (q) (th:dot (th:sub q c) u))
                   (th:hits ents (th:sub c (th:mul u 20000.0)) (th:add c (th:mul u 20000.0)))))
  (foreach t1 ts
    (if (and (< t1 -1.0) (or (null tl) (> t1 tl))) (setq tl t1))
    (if (and (> t1 1.0) (or (null tr) (< t1 tr))) (setq tr t1)))
  (setq x0 (th:dot (th:sub p c) u))   ; vi tri diem chon doc tuong
  (cond ((not (and tl tr)) (th:add c (th:mul u (th:r10 x0))))
        ((= md "Giua") (th:add c (th:mul u (/ (+ tl tr) 2.0))))
        ((= md "Mep")
         (if (<= (- x0 tl) (- tr x0))
           (th:add c (th:mul u (+ tl d (/ w 2.0))))
           (th:add c (th:mul u (- tr d (/ w 2.0))))))
        (t (th:add c (th:mul u (+ tl (th:r10 (- x0 tl)))))))
  )

;; ---- Cua di: dung block dong "CUA DI" cua Form_cad (khuon + canh + cung) ----
;; bbox ngang (theo X) cua block
(defun th:xext (e / b) (setq b (th:bbox e)) (if b (- (caadr b) (caar b)) 0.0))

;; Chinh thong so dong do rong: thu tung thuoc tinh do dai, giu cai lam bbox = w
(defun th:fitwidth (e w / o done old)
  (setq o (vlax-ename->vla-object e))
  (foreach d (vlax-invoke o 'GetDynamicBlockProperties)
    (if (and (not done) (= (vla-get-ReadOnly d) :vlax-false)
             (wcmatch (strcase (vla-get-PropertyName d)) "DISTANCE*,DO RONG*,RONG*,WIDTH*"))
      (progn
        (setq old (vlax-variant-value (vla-get-Value d)))
        (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-Value (list d (vlax-make-variant (float w) vlax-vbDouble)))))
          (if (< (abs (- (th:xext e) w)) 2.0)
            (setq done T)
            (vl-catch-all-apply 'vla-put-Value (list d (vlax-make-variant old vlax-vbDouble))))))))
  done)

;; O = goc lo phia ban le, mat tuong phia mo; h = ben ban le (+-1 theo u), s = phia mo (+-1 theo n)
;; Block cua di THANG (CD1C/CD2C/CD4C_THANG): goc block tai mep ngoai khuon ben BAN LE, tren mat tuong phia mo,
;; truc X block chay tu ban le sang khuon ben kia, canh mo ve +Y, khuon an vao tuong ve -Y.
(defun th:door-blk (c u n tw w s h ty / nm e o ip ok sx x0)
  (setq nm (th:get (cond ((= ty "2") "BLK_CD2") ((= ty "4") "BLK_CD4") (t "BLK_CD1"))))
  (if (not (tblsearch "BLOCK" nm)) (th:napmau-auto))
  (if (tblsearch "BLOCK" nm)
    (progn
      (setq o (vla-InsertBlock (th:ms) (th:vp '(0 0)) nm 1.0 1.0 1.0 0.0)
            e (vlax-vla-object->ename o))
      (vla-put-Layer o (th:lay "LAY_CUA"))
      (setq sx 1.0 x0 (th:xext e))
      (setq ok (or (< (abs (- x0 w)) 2.0) (th:fitwidth e w)))
      ;; khong co thong so do rong -> co gian theo X cho dung lo
      (if (and (not ok) (> x0 1.0)) (setq sx (/ w x0) ok T))
      (if (not ok)
        (progn (vla-Delete o)
               (princ (strcat "\n  [THANG] Khong chen duoc block " nm " -> ve cua bang net."))
               nil)
        (progn
          (setq ip (th:add (th:add c (th:mul u (* h (/ w 2.0)))) (th:mul n (* s (/ tw 2.0)))))
          (if (< (* h s) 0)
            (progn (vla-put-XScaleFactor o sx) (vla-put-Rotation o (angle '(0 0) (th:mul u (- h)))))
            (progn (vla-put-XScaleFactor o (- sx)) (vla-put-Rotation o (angle '(0 0) (th:mul u h)))))
          (vla-put-InsertionPoint o (th:vp ip))
          e)))))

;; Cua ve bang net (khi khong co block): khuon 2 ben 50x60, canh day 40 co 2 net dung, cung mo
(defun th:door-draw (c u n tw w s h ty / lay fr lw hinge tip a1 a2 jambs)
  (setq lay (th:lay "LAY_CUA") fr 50.0)
  (setq jambs (list (th:add c (th:mul u (/ w 2.0))) (th:sub c (th:mul u (/ w 2.0)))))
  ;; khuon
  (foreach j (list (list (car jambs) -1.0) (list (cadr jambs) 1.0))
    (setq a1 (th:add (car j) (th:mul n (* s (/ tw 2.0)))))
    (th:pl (list a1 (th:add a1 (th:mul u (* (cadr j) fr)))
                 (th:sub (th:add a1 (th:mul u (* (cadr j) fr))) (th:mul n (* s 60.0)))
                 (th:sub a1 (th:mul n (* s 60.0)))) T lay))
  (foreach lf (if (member ty '("2" "4"))
                (list (list (car jambs) 1.0 (/ (- w (* 2 fr)) 2.0)) (list (cadr jambs) -1.0 (/ (- w (* 2 fr)) 2.0)))
                (list (list (if (> h 0) (car jambs) (cadr jambs)) h (- w (* 2 fr)))))
    (setq hinge (th:add (th:sub (car lf) (th:mul u (* (cadr lf) fr))) (th:mul n (* s (/ tw 2.0))))
          lw (caddr lf) tip (th:add hinge (th:mul n (* s lw))))
    (th:pl (list hinge tip (th:sub tip (th:mul u (* (cadr lf) 40.0))) (th:sub hinge (th:mul u (* (cadr lf) 40.0)))) T lay)
    (foreach k '(0.15 0.85)
      (th:line (th:add hinge (th:mul n (* s lw k)))
               (th:sub (th:add hinge (th:mul n (* s lw k))) (th:mul u (* (cadr lf) 40.0))) lay))
    (setq a1 (angle hinge tip) a2 (angle hinge (th:sub hinge (th:mul u (* (cadr lf) lw)))))
    (if (< (rem (+ (- a2 a1) (* 4 pi)) (* 2 pi)) pi) (th:arc hinge lw a1 a2 lay) (th:arc hinge lw a2 a1 lay))))

(defun th:opening (isdoor / w ty r p c u n tw q s h half pts md d)
  (th:begin)
  (if isdoor
    (progn (princ "\n=== CDTHANG - Cua di ===")
           (setq w (th:askn "\nRong lo cua (mm)" "CUA_DI_W" T))
           (initget "1 2 4")
           (setq ty (getkword "\nSo canh [1/2/4] <1>: ")) (if (not ty) (setq ty "1")))
    (progn (princ "\n=== CSTHANG - Cua so ===")
           (setq w (th:askn "\nRong lo cua so (mm)" "CUA_SO_W" T))))
  (initget "Giua Mep Tudo")
  (setq md (getkword (strcat "\nVi tri lo [Giua/Mep/Tudo] <" (th:get "CUA_POS") ">: ")))
  (if md (th:set "CUA_POS" md) (setq md (th:get "CUA_POS")))
  (princ (cond ((= md "Giua") "\n  Giua = lo nam giua doan tuong (giua 2 mep tuong/cot gan nhat).")
               ((= md "Mep") "\n  Mep = lo cach mep tuong gan diem chon 1 khoang co dinh.")
               (t "\n  Tudo = tai diem chon, khoang cach tu mep lam tron 10 mm.")))
  (if (= md "Mep") (setq d (th:askn "\nCach mep tuong (mm)" "CUA_MEP" T)))
  (while (setq p (getpoint "\nChon diem tren doan tuong dat cua (Enter = xong): "))
    (setq p (trans p 1 0) p (list (car p) (cadr p)))
    (if (not (setq r (th:wall-at p)))
      (princ "\n  Khong tim thay tuong (polyline kin layer tuong) tai diem nay.")
      (progn
        (setq c (car r) u (cadr r) n (caddr r) tw (cadddr r) half (/ w 2.0))
        (setq c (th:door-pos p c u w md d))
        (setq pts (list (th:add (th:sub c (th:mul u half)) (th:mul n (+ 2.0 (/ tw 2.0))))
                        (th:add (th:add c (th:mul u half)) (th:mul n (+ 2.0 (/ tw 2.0))))
                        (th:sub (th:add c (th:mul u half)) (th:mul n (+ 2.0 (/ tw 2.0))))
                        (th:sub (th:sub c (th:mul u half)) (th:mul n (+ 2.0 (/ tw 2.0))))))
        (th:cut-opening pts)
        (if isdoor
          (progn
            (setq q (getpoint (trans c 0 1) "\n  Chon 1 diem ve phia MO cua, lech ve ben BAN LE: "))
            (setq q (if q (trans q 1 0) (th:add c n)))
            (setq s (th:sgn (th:dot (th:sub q c) n)) h (th:sgn (th:dot (th:sub q c) u)))
            (if (not (th:door-blk c u n tw w s h ty)) (th:door-draw c u n tw w s h ty))
            (th:door-tag c n (- s) (th:nexttag "D") w (th:get "CUA_DI_H") 0.0))
          (progn
            (foreach o (list (/ tw 2.0) (/ tw -2.0))
              (th:line (th:add (th:sub c (th:mul u half)) (th:mul n o)) (th:add (th:add c (th:mul u half)) (th:mul n o)) (th:lay "LAY_THAY")))
            (setq s (th:sgn (th:dot (th:sub p c) n)))
            (th:door-tag c n s (th:nexttag "S") w (th:get "CUA_SO_H") (th:get "CUA_SO_BE"))))
        (princ (strcat "\n  -> Lo " (rtos w 2 0) " trong tuong day " (rtos tw 2 0) ".")))))
  (th:end))

(defun c:CDTHANG () (th:opening T))
(defun c:CSTHANG () (th:opening nil))


;; =====================================================================
;; 5. DTTHANG - DIM MAT BANG 3 LOP
;; =====================================================================
(defun c:DTTHANG ( / hor ss ents axes xs ys geo b gx1 gy1 gx2 gy2 sides md hitl tw rows vax vref hs us d)
  (th:begin)
  (princ "\n=== DTTHANG - Dim mat bang (lop 1 chi tiet, lop 2 truc, lop 3 tong) ===")
  (princ "\nQuet chon toan bo mat bang (truc + tuong + cot + cua): ")
  (setq ents (th:sslist (ssget)))
  (foreach e ents
    (setq d (entget e))
    (cond ((and (= (cdr (assoc 0 d)) "LINE") (= (strcase (cdr (assoc 8 d))) (strcase (th:get "LAY_TIM"))))
           (setq axes (cons e axes))
           (if (< (abs (- (car (cdr (assoc 10 d))) (car (cdr (assoc 11 d))))) 1.0) (setq xs (cons (car (cdr (assoc 10 d))) xs)))
           (if (< (abs (- (cadr (cdr (assoc 10 d))) (cadr (cdr (assoc 11 d))))) 1.0) (setq ys (cons (cadr (cdr (assoc 10 d))) ys))))
          ((member (strcase (cdr (assoc 8 d))) (mapcar 'strcase (list (th:get "LAY_TUONG") (th:get "LAY_COT") (th:get "LAY_CUA") (th:get "LAY_KINH"))))
           (if (not (member (cdr (assoc 0 d)) '("HATCH" "TEXT" "MTEXT" "DIMENSION"))) (setq geo (cons e geo))))))
  (setq xs (th:uniq xs 5.0) ys (th:uniq ys 5.0))
  (foreach e geo
    (if (setq b (th:bbox e))
      (setq gx1 (if gx1 (min gx1 (caar b)) (caar b)) gy1 (if gy1 (min gy1 (cadar b)) (cadar b))
            gx2 (if gx2 (max gx2 (caadr b)) (caadr b)) gy2 (if gy2 (max gy2 (cadadr b)) (cadadr b)))))
  (if (and (null gx1) (null xs)) (progn (princ "\nKhong co truc hoac tuong trong vung chon.") (exit)))
  (if (null gx1) (setq gx1 (car xs) gx2 (last xs) gy1 (car ys) gy2 (last ys)))
  (initget "Tatca Duoi Tren Trai Phai")
  (setq sides (getkword "\nPhia dim [Tatca/Duoi/Tren/Trai/Phai] <Tatca>: "))
  (setq sides (cond ((= sides "Duoi") '("D")) ((= sides "Tren") '("T")) ((= sides "Trai") '("L")) ((= sides "Phai") '("P")) (t '("D" "T" "L" "P"))))
  (princ "\n  Balop = 3 lop dim; Chitiet = chi lop 1 (khi da co dim truc tu VLTTHANG).")
  (initget "Balop Chitiet")
  (setq md (getkword "\nLop dim [Balop/Chitiet] <Balop>: "))
  (setq tw (th:get "TUONG_T"))
  (foreach sd sides
    (setq hor (member sd '("D" "T")))
    (setq us (if hor xs ys))
    ;; mep ngoai cong trinh va truc ngoai cung phia nay
    (setq vref (cond ((= sd "D") gy1) ((= sd "T") gy2) ((= sd "L") gx1) (t gx2)))
    (setq vax (if hor (if ys (if (= sd "D") (car ys) (last ys))) (if xs (if (= sd "L") (car xs) (last xs)))))
    ;; neu mep cong trinh gan truc (< nua lop 1) thi lay truc lam chuan (khop voi VLTTHANG)
    (if (and vax (< (abs (- vref vax)) (* 0.5 (th:rowv 1)))) (setq vref vax))
    ;; duong quet lop chi tiet: chay trong tuong ngoai cung
    (setq hitl (cond ((= sd "D") (list (list (- gx1 10) (+ gy1 (* 0.5 tw))) (list (+ gx2 10) (+ gy1 (* 0.5 tw)))))
                     ((= sd "T") (list (list (- gx1 10) (- gy2 (* 0.5 tw))) (list (+ gx2 10) (- gy2 (* 0.5 tw)))))
                     ((= sd "L") (list (list (+ gx1 (* 0.5 tw)) (- gy1 10)) (list (+ gx1 (* 0.5 tw)) (+ gy2 10))))
                     (t (list (list (- gx2 (* 0.5 tw)) (- gy1 10)) (list (- gx2 (* 0.5 tw)) (+ gy2 10))))))
    (setq hs (mapcar '(lambda (q) (if hor (car q) (cadr q))) (th:hits geo (car hitl) (cadr hitl))))
    (setq hs (th:uniq (append hs (if hor (list gx1 gx2) (list gy1 gy2))) 5.0))
    (setq rows (list (list 1 hs)))
    (if (/= md "Chitiet")
      (setq rows (append rows (list (list 2 us) (list 3 (list (car hs) (last hs)))))))
    (th:dimside sd rows vref))
  (princ "\n-> Xong dim. Kiem tra va xoa dim trung (neu co).")
  (th:end))

;; =====================================================================
;; 6. CAOTHANG - CAO DO
;; =====================================================================
(defun th:cos (p val vis flip / e m)
  (if (setq e (th:ins (th:get "BLK_COS") p (* (th:get "SC_COS") (th:k)) 0.0 (th:lay "LAY_CAODO")))
    (progn
      (if (not (th:dyn e "VISIB" vis)) (th:dyn e "HIEN" vis))
      (if (not (th:att e (th:get "ATT_COS") val))
        (foreach a (vlax-invoke (vlax-ename->vla-object e) 'GetAttributes) (vla-put-TextString a val)))
      (th:attsty e (th:get "COS_WF"))
      ;; lat trai: dung lenh MIRROR voi MIRRTEXT 0 de chu khong bi nguoc
      (if flip
        (progn
          (setq m (list (getvar "MIRRTEXT") (getvar "OSMODE")))
          (setvar "MIRRTEXT" 0) (setvar "OSMODE" 0)
          (command "_.MIRROR" e "" (trans p 0 1) (trans (list (car p) (+ (cadr p) 100.0)) 0 1) "_Y")
          (setvar "MIRRTEXT" (car m)) (setvar "OSMODE" (cadr m))
          (setq e (entlast))))
      ;; lat xuong duoi (khi 2 cao do sat nhau)
      (if *th:cosv*
        (progn
          (setq m (list (getvar "MIRRTEXT") (getvar "OSMODE")))
          (setvar "MIRRTEXT" 0) (setvar "OSMODE" 0)
          (command "_.MIRROR" e "" (trans p 0 1) (trans (list (+ (car p) 100.0) (cadr p)) 0 1) "_Y")
          (setvar "MIRRTEXT" (car m)) (setvar "OSMODE" (cadr m))
          (setq e (entlast))))))
  e)

(defun c:CAOTHANG ( / md p v base flip s)
  (th:begin)
  (princ "\n=== CAOTHANG - Cao do ===")
  (initget "MatBang MatDung")
  (setq md (getkword (strcat "\nLoai cao do [MatBang/MatDung] <" (if *th:cosmd* *th:cosmd* "MatBang") ">: ")))
  (if md (setq *th:cosmd* md) (setq md (if *th:cosmd* *th:cosmd* "MatBang")))
  (if (= md "MatBang")
    (while (setq p (getpoint "\nDiem dat cao do (Enter = xong): "))
      (setq v (getreal (strcat "\nCao do (m) <" (if *th:coslast* (rtos *th:coslast* 2 3) "0.000") ">: ")))
      (if v (setq *th:coslast* v) (setq v (if *th:coslast* *th:coslast* 0.0)))
      (th:cos (trans p 1 0) (th:fmtm (th:r10 (* v 1000.0))) (th:get "VIS_COS_MB") nil))
    (progn
      (setq base (getpoint (strcat "\nChon diem cot +-0.000 tren mat dung" (if *th:cosbase* " <giu diem cu>" "") ": ")))
      (if base (setq *th:cosbase* (trans base 1 0)))
      (if *th:cosbase*
        (progn
          (initget "Phai Trai")
          (setq s (getkword "\nHuong ky hieu [Phai/Trai] <Phai>: "))
          (setq flip (= s "Trai"))
          (while (setq p (getpoint "\nDiem dat cao do (bat dung cao do can ghi, Enter = xong): "))
            (setq p (trans p 1 0))
            (th:cos p (th:fmtm (th:r10 (- (cadr p) (cadr *th:cosbase*)))) (th:get "VIS_COS_MD") flip))))))
  (th:end))

;; =====================================================================
;; 7. VMDTHANG - MAT DUNG TU MAT BANG
;;  - Moi tang quet 1 mat bang; pick 2 mep nha (trai -> phai, dung ngoai nhin vao).
;;  - Doc tuong/cot (layer tuong, cot), ke ca trong block (tu explode tam roi xoa).
;;  - Lo trong tuong mat tien = cua; nhan dang: block cua / net G-Cua = cua di; net thay = cua so;
;;    ky hieu doorname (D1 900x2200, SILL) neu co thi lay kich thuoc theo ky hieu.
;;  - Lo co tuong lui phia sau = lo gia (ve lo + lan can + cua cua tuong phia sau).
;;  - Ve: net bao tung tang, duong san, lo cua (+ phao), mai, truc + bong, dim 3 lop 2 ben, cao do 2 ben.
;; =====================================================================
(setq *md:skip* nil)

;; ---- explode tam de doc hinh hoc (khong lam thay doi ban ve) ----
(defun md:lay (o play / l)
  (setq l (vla-get-Layer o))
  (if (and play (= l "0")) play l))

(defun md:pt2 (p) (list (car p) (cadr p)))

(defun md:flat1 (o depth play / nm l pts i n cl objs)
  (setq l (md:lay o play) nm (vla-get-ObjectName o))
  (cond
    ((= nm "AcDbLine")
     (setq *md:recs* (cons (list "SEG" (md:pt2 (vlax-get o 'StartPoint)) (md:pt2 (vlax-get o 'EndPoint)) (strcase l)) *md:recs*)))
    ((= nm "AcDbPolyline")
     (setq pts (vlax-get o 'Coordinates) cl (= (vla-get-Closed o) :vlax-true) n nil)
     (while pts (setq n (cons (list (car pts) (cadr pts)) n) pts (cddr pts)))
     (setq n (reverse n) i 0)
     (repeat (if cl (length n) (1- (length n)))
       (setq *md:recs* (cons (list "SEG" (nth i n) (nth (rem (1+ i) (length n)) n) (strcase l)) *md:recs*) i (1+ i))))
    ((= nm "AcDbArc")
     (setq *md:recs* (cons (list "ARC" (md:pt2 (vlax-get o 'Center)) nil (strcase l)) *md:recs*)))
    ((= nm "AcDbText")
     (setq *md:recs* (cons (list "TXT" (md:pt2 (vlax-get o 'InsertionPoint)) (vla-get-TextString o) (strcase l)) *md:recs*)))
    ((= nm "AcDbBlockReference")
     (setq nm (strcase (vla-get-EffectiveName o)))
     (if (= depth 0)
       (setq *md:recs* (cons (list "INS" (md:pt2 (vlax-get o 'InsertionPoint)) nm (strcase l)
                                   (if (= (vla-get-HasAttributes o) :vlax-true)
                                     (mapcar '(lambda (a) (cons (strcase (vla-get-TagString a)) (vla-get-TextString a)))
                                             (vlax-invoke o 'GetAttributes))))
                             *md:recs*))
       (setq *md:recs* (cons (list "INS" (md:pt2 (vlax-get o 'InsertionPoint)) nm (strcase l) nil) *md:recs*)))
     (if (and (< depth 4)
              (not (member nm (mapcar 'strcase (list (th:get "BLK_CUA") (th:get "BLK_TRUC") (th:get "BLK_COS"))))))
       (progn
         (setq objs (vl-catch-all-apply 'vlax-invoke (list o 'Explode)))
         (if (not (vl-catch-all-error-p objs))
           (foreach s objs (vl-catch-all-apply 'md:flat1 (list s (1+ depth) l)) (vl-catch-all-apply 'vla-Delete (list s))))))))
  T)

(defun md:flat (ents)
  (setq *md:recs* nil)
  (foreach e ents (vl-catch-all-apply 'md:flat1 (list (vlax-ename->vla-object e) 0 nil)))
  *md:recs*)

;; ---- he truc mat dung: A = mep trai, u = trai->phai, n = huong ra ngoai (ve phia nguoi nhin) ----
(defun md:uv (p) (list (th:dot (th:sub p *md:A*) *md:u*) (th:dot (th:sub p *md:A*) *md:n*)))

;; Gop khoang [a b] -> list khoang roi nhau
(defun md:merge (ivs / r)
  (foreach iv (vl-sort ivs '(lambda (x y) (< (car x) (car y))))
    (if (and r (<= (car iv) (+ (cadar r) 5.0)))
      (setq r (cons (list (caar r) (max (cadar r) (cadr iv))) (cdr r)))
      (setq r (cons iv r))))
  (reverse r))

;; Khe ho trong [u1 u2] cua danh sach khoang (>= wmin)
(defun md:gaps (ivs u1 u2 wmin / r cur)
  (setq cur u1)
  (foreach iv (md:merge ivs)
    (if (> (- (car iv) cur) wmin) (setq r (cons (list cur (car iv)) r)))
    (setq cur (max cur (cadr iv))))
  (if (> (- u2 cur) wmin) (setq r (cons (list cur u2) r)))
  (reverse r))

;; Doc chu "900x2200" -> (900 2200); "+0.900" -> 900
(defun md:wh (s / l) (setq l (th:split (strcase s) "X*")) (if (cadr l) (list (atof (car l)) (atof (cadr l)))))
(defun md:sill (s)
  (setq s (vl-string-subst "" "%%P" (strcase s)))
  (if (distof s 2) (* 1000.0 (distof s 2))))

;; Quy tac cua so (chu nha): trong lo cua co >= 2 net song song tuong noi 2 mep lo
;; (2 net noi 2 mep tuong hoac hinh chu nhat dat giua 2 mep tuong) -> cua so. Con lai: cua di.
;; ga gb: 2 mep lo theo phuong tuong; ta tb: 2 mat tuong. flip T: phuong tuong = v (mat cat)
(defun md:winrule (recs ga gb ta tb flip / skip n a b lo hi)
  (setq skip (mapcar 'strcase (list (th:get "LAY_TUONG") (th:get "LAY_COT") (th:get "LAY_TIM")
                                    (th:get "DIM_LAY") (th:get "LAY_HATCH") (th:get "TXT_LAY")))
        n 0 lo (min ta tb) hi (max ta tb))
  (foreach r recs
    (if (and (= (car r) "SEG") (not (member (cadddr r) skip)))
      (progn
        (setq a (md:uv (cadr r)) b (md:uv (caddr r)))
        (if flip (setq a (reverse a) b (reverse b)))
        (if (and (< (abs (- (cadr a) (cadr b))) 2.0)
                 (>= (cadr a) (- lo 60.0)) (<= (cadr a) (+ hi 60.0))
                 (>= (- (min gb (max (car a) (car b))) (max ga (min (car a) (car b)))) (* 0.8 (- gb ga))))
          (setq n (1+ n))))))
  (>= n 2))

;; Cua so <= 600 rong: o thoang WC vuong (cao = rong quet duoc), day cao hon san 1800. Tra ve (u1 u2 sill cao) hoac nil
(defun md:vent (u1 u2)
  (if (<= (- u2 u1) 600.0) (list u1 u2 1800.0 (th:r10 (- u2 u1)))))

;; Nhan dang 1 lo (g1 g2) trong dai tuong (v tu vlo den vhi). Tra ve (u1 u2 kieu sill cao)
(defun md:classify (g1 g2 vlo vhi recs / door win tag td best d uv w-h sl ty vt)
  (foreach r recs
    (setq uv (md:uv (if (= (car r) "SEG") (th:mul (th:add (cadr r) (caddr r)) 0.5) (cadr r))))
    (cond
      ((and (= (car r) "INS") (= (caddr r) (strcase (th:get "BLK_CUA"))))
       (setq d (+ (abs (- (car uv) (/ (+ g1 g2) 2.0))) (* 0.3 (abs (- (cadr uv) (/ (+ vlo vhi) 2.0))))))
       (if (and (< (car uv) (+ g2 300)) (> (car uv) (- g1 300)) (< (abs (- (cadr uv) (/ (+ vlo vhi) 2.0))) 3000)
                (or (null best) (< d best)))
         (setq best d tag (nth 4 r))))
      ((and (> (car uv) (+ g1 1)) (< (car uv) (- g2 1)) (> (cadr uv) (- vlo 150)) (< (cadr uv) (+ vhi 1500)))
       (cond ((or (= (cadddr r) (strcase (th:get "LAY_CUA")))
                  (and (= (car r) "INS") (wcmatch (caddr r) "CD*,*CUA*,*DOOR*")))
              (setq door T))
))))
  (setq win (md:winrule recs g1 g2 vlo vhi nil))
  (setq ty (cond (win "S") (door "D") (t "O")))
  (if tag
    (progn
      (if (setq td (cdr (assoc "D1" tag))) (setq ty (cond ((wcmatch (strcase td) "D*") "D") ((wcmatch (strcase td) "S*") "S") (t ty))))
      (if (setq td (cdr (assoc "DIMENSION" tag))) (setq w-h (md:wh td)))
      (if (setq td (cdr (assoc "SILL" tag))) (setq sl (md:sill td)))))
  (if (and (= ty "S") (not w-h) (setq vt (md:vent g1 g2)))
    (list (car vt) (cadr vt) "S" (caddr vt) (cadddr vt))
    (list g1 g2 ty
          (th:r10 (cond (sl sl) ((= ty "S") (th:get "CUA_SO_BE")) (t 0.0)))
          (th:r10 (cond (w-h (cadr w-h)) ((= ty "S") (th:get "CUA_SO_H")) (t (th:get "CUA_DI_H")))))))

;; Doc 1 tang -> (umin umax openings loggias axes)
;;  openings: (u1 u2 kieu sill cao) ; loggias: (u1 u2)
(defun md:scan (recs / walls par vmax band vlo vhi u1 u2 gaps ops logs deep dmax dband dg uv a b axes)
  (setq walls (mapcar 'strcase (list (th:get "LAY_TUONG") (th:get "LAY_COT"))))
  (foreach r recs
    (if (and (= (car r) "SEG") (member (cadddr r) walls) (> (distance (cadr r) (caddr r)) 20.0))
      (progn
        (setq a (md:uv (cadr r)) b (md:uv (caddr r)))
        (setq u1 (if u1 (min u1 (car a) (car b)) (min (car a) (car b)))
              u2 (if u2 (max u2 (car a) (car b)) (max (car a) (car b))))
        (if (and (< (abs (- (cadr a) (cadr b))) 2.0)
                 (or (null *md:vref*) (<= (cadr a) (+ *md:vref* 200.0))))
          (setq par (cons (list (min (car a) (car b)) (max (car a) (car b)) (/ (+ (cadr a) (cadr b)) 2.0)) par))))))
  ;; truc (G-Tim vuong goc mat dung)
  (foreach r recs
    (if (and (= (car r) "SEG") (= (cadddr r) (strcase (th:get "LAY_TIM"))))
      (progn (setq a (md:uv (cadr r)) b (md:uv (caddr r)))
             (if (and (< (abs (- (car a) (car b))) 2.0) (> (abs (- (cadr a) (cadr b))) 500.0))
               (setq axes (cons (car a) axes))))))
  (if par
    (progn
      (setq vmax (apply 'max (mapcar 'caddr par)))
      (setq band (vl-remove-if-not '(lambda (s) (>= (caddr s) (- vmax (th:get "MD_BAND")))) par))
      (setq vlo (apply 'min (mapcar 'caddr band)) vhi vmax)
      (setq gaps (md:gaps (mapcar '(lambda (s) (list (car s) (cadr s))) band) u1 u2 300.0))
      (foreach g gaps
        ;; tuong lui phia sau trong khe -> lo gia
        (setq deep (vl-remove-if-not '(lambda (s) (and (< (caddr s) (- vlo 300.0)) (>= (caddr s) (- vlo (th:get "MD_LOGGIA")))
                                                   (> (cadr s) (+ (car g) 5)) (< (car s) (- (cadr g) 5)))) par))
        (if (and deep (not (and (<= (car g) (+ u1 1.0)) (>= (cadr g) (- u2 1.0)))))
          (progn
            (setq logs (cons g logs))
            (setq dmax (apply 'max (mapcar 'caddr deep)))
            (setq dband (vl-remove-if-not '(lambda (s) (>= (caddr s) (- dmax (th:get "MD_BAND")))) deep))
            (foreach dg (md:gaps (mapcar '(lambda (s) (list (max (car s) (car g)) (min (cadr s) (cadr g)))) dband) (car g) (cadr g) 300.0)
              (setq ops (cons (md:classify (car dg) (cadr dg) (apply 'min (mapcar 'caddr dband)) dmax recs) ops))))
          (setq ops (cons (md:classify (car g) (cadr g) vlo vhi recs) ops))))
      (list u1 u2 (reverse ops) (reverse logs) (th:uniq axes 5.0)
            (if *md:vref* (md:balc2 recs *md:vref*) (md:balc recs vmax u1 u2)) vmax))))

;; Ban cong tang tren: moi net tuong/lan can nho ra ngoai mat tuong tang 1 (vref) > 200
(defun md:balc2 (recs vref / lays a b pts r)
  (setq lays (mapcar 'strcase (list (th:get "LAY_THAY") (th:get "LAY_KINH") (th:get "LAY_MANH")
                                    (th:get "LAY_COT") (th:get "LAY_TUONG"))))
  (foreach rr recs
    (if (and (= (car rr) "SEG") (member (cadddr rr) lays))
      (foreach q (list (md:uv (cadr rr)) (md:uv (caddr rr)))
        (if (> (cadr q) (+ vref 200.0)) (setq pts (cons q pts))))))
  (if (and pts (> (- (apply 'max (mapcar 'car pts)) (apply 'min (mapcar 'car pts))) 500.0))
    (list (list (apply 'min (mapcar 'car pts)) (apply 'max (mapcar 'car pts))
                (- (apply 'max (mapcar 'cadr pts)) vref)))))

;; Ban cong: cac net song song mat tien nam NGOAI mat tuong (vmax+200 .. vmax+MD_BANCONG)
;; tren layer lan can/kinh/manh/be tong/tuong. Tra ve ((u1 u2 do_vuon) ...)
(defun md:balc (recs vmax u1 u2 / lays a b cand r cur dep)
  (setq lays (mapcar 'strcase (list (th:get "LAY_THAY") (th:get "LAY_KINH") (th:get "LAY_MANH")
                                    (th:get "LAY_COT") (th:get "LAY_TUONG"))))
  (foreach rr recs
    (if (and (= (car rr) "SEG") (member (cadddr rr) lays))
      (progn
        (setq a (md:uv (cadr rr)) b (md:uv (caddr rr)))
        (if (and (< (abs (- (cadr a) (cadr b))) 2.0)
                 (> (abs (- (car a) (car b))) 500.0)
                 (> (cadr a) (+ vmax 200.0))
                 (<= (cadr a) (+ vmax (th:get "MD_BANCONG") 1.0)))
          (setq cand (cons (list (max u1 (min (car a) (car b))) (min u2 (max (car a) (car b))) (- (cadr a) vmax)) cand))))))
  (setq cand (vl-remove-if '(lambda (c) (< (- (cadr c) (car c)) 500.0)) cand))
  (setq cand (vl-sort cand '(lambda (x y) (< (car x) (car y)))))
  (foreach c cand
    (if (and cur (<= (car c) (+ (cadr cur) 10.0)))
      (setq cur (list (car cur) (max (cadr cur) (cadr c)) (max (caddr cur) (caddr c))))
      (progn (if cur (setq r (cons cur r))) (setq cur c))))
  (if cur (setq r (cons cur r)))
  (reverse r))

;; Ghi nho 1 bong truc (ten + vi tri) vao *md:allbub*
(defun md:bub (e / o)
  (setq o (vlax-ename->vla-object e))
  (if (= (strcase (vla-get-EffectiveName o)) (strcase (th:get "BLK_TRUC")))
    (foreach a (vlax-invoke o 'GetAttributes)
      (if (= (strcase (vla-get-TagString a)) (strcase (th:get "ATT_TRUC")))
        (setq *md:allbub* (cons (list "B" (md:pt2 (vlax-get o 'InsertionPoint)) (vla-get-TextString a)) *md:allbub*))))))

;; Ten truc tai vi tri u: tim bong truc gan duong truc
(defun md:axname (ua recs / best d uv r nm)
  (foreach r recs
    (if (and (= (car r) "INS") (= (caddr r) (strcase (th:get "BLK_TRUC"))))
      (progn (setq uv (md:uv (cadr r)) d (abs (- (car uv) ua)))
             (if (and (< d 50.0) (or (null best) (< d best)))
               (setq best d nm (cdr (assoc (strcase (th:get "ATT_TRUC")) (nth 4 r))))))))
  (if (and (null nm) *md:allbub*)
    (foreach r *md:allbub*
      (setq uv (md:uv (cadr r)) d (abs (- (car uv) ua)))
      (if (and (< d 50.0) (or (null best) (< d best))) (setq best d nm (caddr r)))))
  nm)

;; ---- ve ----
(defun md:X (u) (+ *md:x0* (- u *md:U0*)))
(defun md:Y (z) (+ *md:y0* z))
(defun md:rect (u1 z1 u2 z2 lay) (th:pl (list (list (md:X u1) (md:Y z1)) (list (md:X u2) (md:Y z1)) (list (md:X u2) (md:Y z2)) (list (md:X u1) (md:Y z2))) T lay))
(defun md:hl (u1 u2 z lay) (th:line (list (md:X u1) (md:Y z)) (list (md:X u2) (md:Y z)) lay))

(defun md:opening (op z0 ztop pw / u1 u2 zb zt lay lm)
  ;; mau nha a Long: lo cua = G-Manh, phao = G-Thay
  (setq u1 (car op) u2 (cadr op) lay (th:lay "LAY_MANH") lm (th:lay "LAY_THAY"))
  (setq zb (+ z0 (nth 3 op)) zt (min (+ zb (nth 4 op)) (- ztop 100.0)))
  (if (= (caddr op) "O") (setq zt (- ztop (th:get "MD_DAM"))))
  (md:rect u1 zb u2 zt lay)
  (if (> pw 0)
    (if (= (caddr op) "S")
      (md:rect (- u1 pw) (- zb pw) (+ u2 pw) (+ zt pw) lm)
      (th:pl (list (list (md:X (- u1 pw)) (md:Y zb)) (list (md:X (- u1 pw)) (md:Y (+ zt pw)))
                   (list (md:X (+ u2 pw)) (md:Y (+ zt pw))) (list (md:X (+ u2 pw)) (md:Y zb))) nil lm)))
  (list zb zt))

(defun md:cosmark (x z flip / e)
  (th:cos (list x (md:Y z)) (th:fmtm z) (th:get "VIS_COS_MD") flip))

;; Ghi cac moc cao do 1 ben. 2 moc sat nhau: lat moc duoi xuong; neu moc duoi cung sat
;; moc duoi nua thi moi day ra xa them.
(defun md:levmarks (zl dimx xs sd / k n i z zb za cb ca xx)
  (setq k (th:k) n (length zl) i 0)
  (foreach z zl
    (setq zb (if (> i 0) (nth (1- i) zl)) za (if (< (1+ i) n) (nth (1+ i) zl)))
    (setq ca (and za (< (- za z) (* 700.0 k)))
          cb (and zb (< (- z zb) (* 700.0 k))))
    (setq *th:cosv* nil xx xs)
    (cond
      ((and ca (not cb)) (setq *th:cosv* T))
      ((and ca cb) (setq xx (if (= sd "L") (- xs (* 1600.0 k)) (+ xs (* 1600.0 k))))))
    (th:line (list dimx (md:Y z)) (list xx (md:Y z)) (th:lay "DIM_LAY"))
    (md:cosmark xx z (= sd "L"))
    (setq *th:cosv* nil i (1+ i))))

(defun md:title (s x y) (th:text (list x y) s "TXT_H_TD" "TXT_STY_TD"))

(defun c:VMDTHANG ( / hs nen mai pw pd nf i ss sslist prev recs plans pa pb p0 lv z uL uR ops zs tot top
                     ax axn axes allax ztop k lft rgt dimx xs ext roofL roofR ttl nms ms fl cnt)
  (th:begin)
  (princ "\n=== VMDTHANG - Ve mat dung tu mat bang ===")
  (if (not (th:form "md")) (progn (princ "\nDa huy.") (exit)))
  (setq hs (th:parse-dist (th:get "MD_TANG")) nen (th:get "MD_NEN") mai (th:get "MD_MAI")
        pw (th:get "MD_PHAO") pd (th:get "MD_PHAO_DAY"))
  (if (not hs) (progn (princ "\nChua co chieu cao tang.") (exit)))
  (setq mai (th:maikind mai))
  ;; mat bang tung tang
  (setq nf (length hs) i 1)
  (while (<= i nf)
    (princ (strcat "\nQuet chon MAT BANG TANG " (itoa i) (if (> i 1) " (Enter = giong tang duoi)" "") ": "))
    (setq ss (ssget))
    (if (and (= i 1) (null ss)) (progn (princ "\nChua chon mat bang tang 1.") (exit)))
    (if ss
      (progn
        (setq pa (getpoint (strcat "\n  Tang " (itoa i) ": pick GOC TUONG BEN TRAI (dung ngoai nha nhin vao; cung 1 goc tuong o moi tang, khong pick mep ban cong): ")))
        (if (not pa) (exit))
        (setq pa (md:pt2 (trans pa 1 0)))
        (if (= i 1)
          (progn
            (setq pb (getpoint (trans pa 0 1) "\n  Tang 1: pick GOC TUONG BEN PHAI: "))
            (if (not pb) (exit))
            (setq pb (md:pt2 (trans pb 1 0))
                  *md:u* (th:dir (angle pa pb)) *md:n* (list (cadr *md:u*) (- (car *md:u*))) *md:A1* pa)))
        (setq prev (list (th:sslist ss) pa))))
    (setq sslist (append sslist (list prev)))
    (setq i (1+ i)))
  (setq *md:A* *md:A1*)
  ;; bong truc toan ban ve (de lay ten truc)
  (setq *th:step* "doc bong truc" *md:allbub* nil)
  (foreach e (th:ssx (list '(0 . "INSERT") (cons 2 (strcat (th:get "BLK_TRUC") ",`*U*"))))
    (vl-catch-all-apply 'md:bub (list e)))
  (princ "\nDang doc mat bang...") (setq *th:step* "doc mat bang")
  (setq i 0 *md:vref* nil)
  (foreach l sslist
    (setq *th:step* (strcat "doc tang " (itoa (1+ i)) " - tach block"))
    (setq *md:A* (cadr l) recs (md:flat (car l)))
    (setq *th:step* (strcat "doc tang " (itoa (1+ i)) " - nhan dang"))
    (setq fl (vl-catch-all-apply 'md:scan (list recs)))
    (setq *th:step* (strcat "doc tang " (itoa (1+ i)) " - ghi ket qua"))
    (if (vl-catch-all-error-p fl)
      (progn (princ (strcat "\n[THANG] Loi khi doc tang " (itoa (1+ i)) ": " (vl-catch-all-error-message fl))) (exit)))
    (if (not fl) (progn (princ (strcat "\nTang " (itoa (1+ i)) ": khong thay tuong (layer " (th:get "LAY_TUONG") ").")) (exit)))
    (if (= i 0) (setq *md:recs1* recs *md:vref* (nth 6 fl)))
    (setq plans (append plans (list fl)) i (1+ i))
    (princ (strcat "\n  Tang " (itoa i) ": rong " (rtos (- (cadr fl) (car fl)) 2 0) ", "
                   (itoa (length (vl-remove-if-not '(lambda (o) (= (caddr o) "D")) (caddr fl)))) " cua di, "
                   (itoa (length (vl-remove-if-not '(lambda (o) (= (caddr o) "S")) (caddr fl)))) " cua so, "
                   (itoa (length (cadddr fl))) " lo gia, "
                   (itoa (length (nth 5 fl))) " ban cong.")))
  (setq *md:A* *md:A1* *md:vref* nil *th:step* "chon diem +-0.000")
  (setq p0 (getpoint "\nDiem dat cot +-0.000 cua mat dung (goc duoi ben trai nha): "))
  (setq *th:step* "tinh pham vi")
  (if (not p0) (exit))
  (setq p0 (trans p0 1 0) *md:x0* (car p0) *md:y0* (cadr p0))
  (setq *md:U0* (apply 'min (mapcar 'car plans)))
  (setq uL *md:U0* uR (apply 'max (mapcar 'cadr plans)))
  (setq k (th:k) *th:step* "ve tang")
  ;; --- duong dat (G-Thay, dai bang nha)
  (md:hl uL uR (- nen) (th:lay "LAY_THAY"))
  ;; --- tung tang
  (setq z 0.0 i 0 zs (list (- nen) 0.0))
  (foreach fl plans
    (setq ztop (+ z (nth i hs)))
    (md:rect (car fl) (if (= i 0) (- nen) z) (cadr fl) ztop (th:lay "LAY_THAY"))
    (if (= i 0) (md:hl (car fl) (cadr fl) 0.0 (th:lay "LAY_THAY")))
    ;; dai dam san o dinh tang (cao = MD_DAM)
    (md:rect (car fl) (- ztop (th:get "MD_DAM")) (cadr fl) ztop (th:lay "LAY_THAY"))
    (setq zs (append zs (list (- ztop (th:get "MD_DAM")))))
    ;; lo gia: lo mo G-Manh + lan can G-Cua
    (foreach g (cadddr fl)
      (if (and (> i 0) (> (th:get "MD_LANCAN") 0))
        (md:rect (car g) z (cadr g) (+ z (th:get "MD_LANCAN")) (th:lay "LAY_CUA")))
      (md:rect (car g) z (cadr g) (- ztop (th:get "MD_DAM")) (th:lay "LAY_MANH")))
    ;; ban cong: nep san + lan can (tu tang 2)
    (if (> i 0)
      (foreach g (nth 5 fl)
        (md:rect (car g) (- z (th:get "MD_SAN_BC")) (cadr g) z (th:lay "LAY_THAY"))
        (if (> (th:get "MD_LANCAN") 0)
          (progn
            (md:rect (car g) z (cadr g) (+ z (th:get "MD_LANCAN")) (th:lay "LAY_CUA"))
            (setq zs (append zs (list (- z (th:get "MD_SAN_BC")) (+ z (th:get "MD_LANCAN")))))))))
    (foreach op (caddr fl)
      (setq lv (md:opening op z ztop (if pw pw 0.0)))
      (if (/= (caddr op) "O") (setq zs (append zs (list (car lv) (cadr lv))))))
    (setq zs (append zs (list ztop)))
    (setq z ztop i (1+ i)))
  (setq top z)
  ;; --- mai
  (setq roofL uL roofR uR *th:step* "ve mai")
  (cond
    ((= mai "Bang")
     (md:rect uL top uR (+ top (th:get "MD_TUONGMAI")) (th:lay "LAY_THAY"))
     (md:hl (- uL 50) (+ uR 50) (+ top (th:get "MD_TUONGMAI") -100.0) (th:lay "LAY_THAY"))
     (setq top (+ top (th:get "MD_TUONGMAI")) zs (append zs (list top))))
    ((= mai "Hoi")
     (setq roofL (- uL (th:get "MD_MAI_DUA")) roofR (+ uR (th:get "MD_MAI_DUA")))
     (th:pl (list (list (md:X roofL) (md:Y top)) (list (md:X (/ (+ uL uR) 2.0)) (md:Y (+ top (th:get "MD_MAI_H"))))
                  (list (md:X roofR) (md:Y top))) nil (th:lay "LAY_THAY"))
     (th:pl (list (list (md:X uL) (md:Y top)) (list (md:X (/ (+ uL uR) 2.0)) (md:Y (+ top (th:get "MD_MAI_H") -150.0)))
                  (list (md:X uR) (md:Y top))) nil (th:lay "LAY_THAY"))
     (md:hl roofL roofR top (th:lay "LAY_THAY"))
     (setq top (+ top (th:get "MD_MAI_H")) zs (append zs (list top)))))
  (setq *th:step* "truc + dim ngang")
  ;; --- truc + bong + dim ngang
  (setq axes (caddr (cddr (car plans))))
  (setq ext (+ (th:rowv 2) (* k (th:get "DIM_GAP"))))
  (foreach ua axes
    (th:axisline (list (md:X ua) (- (md:Y (- nen)) ext)) (list (md:X ua) (md:Y top)))
    (if (setq axn (md:axname ua *md:recs1*)) (setq nms (cons axn nms)) (setq nms (cons "" nms)))
    (th:bubble (list (md:X ua) (- (md:Y (- nen)) ext (th:bubr))) (car nms)))
  (setq nms (reverse nms))
  (th:dimside "D" (list (list 1 (mapcar 'md:X (th:uniq (append (list uL uR) axes) 5.0)))
                        (list 2 (list (md:X uL) (md:X uR))))
              (md:Y (- nen)))
  (setq *th:step* "dim dung + cao do")
  ;; --- dim dung + cao do 2 ben
  (setq zs (th:uniq zs 5.0))
  (foreach sd '("L" "P")
    (setq dimx (if (= sd "L") (md:X roofL) (md:X roofR)))
    (th:dimside sd (list (list 1 (mapcar 'md:Y zs))
                         (list 2 (mapcar 'md:Y (th:uniq (append (list (- nen) 0.0) (th:cumz hs) (list top)) 5.0)))
                         (list 3 (list (md:Y (- nen)) (md:Y top))))
                dimx)
    (setq xs (if (= sd "L") (- dimx (th:rowv 3) (* k (th:get "DIM_GAP"))) (+ dimx (th:rowv 3) (* k (th:get "DIM_GAP")))))
    (md:levmarks (th:uniq (append (list (- nen) 0.0) (th:cumz hs) (list top)) 5.0) dimx xs sd))
  ;; net cao do G-Tim ngang qua mat dung (nhu mau)
  (foreach zz (th:uniq (append (list (- nen) 0.0) (th:cumz hs) (list top)) 5.0)
    (th:axisline (list (- (md:X roofL) (th:rowv 3)) (md:Y zz)) (list (+ (md:X roofR) (th:rowv 3)) (md:Y zz))))
  (setq *th:step* "ten mat dung")
  ;; --- ten mat dung
  (setq ttl (strcat "M\U+1EB6T \U+0110\U+1EE8NG"
                    (if (and nms (/= (car nms) "") (/= (last nms) "")) (strcat " TR\U+1EE4C " (car nms) "-" (last nms)) "")))
  (md:title ttl (/ (+ (md:X uL) (md:X uR)) 2.0) (- (md:Y (- nen)) ext (* 3.0 (th:bubr)) (* k (th:get "TXT_H_TD"))))
  (princ (strcat "\n-> Xong mat dung " (itoa nf) " tang, cao " (rtos (+ nen top) 2 0) " mm. Kiem tra va bo sung chi tiet."))
  (th:end))

;; =====================================================================
;; 7b. VMCTHANG - MAT CAT tu mat bang (trinh bay theo mau Form_cad kt:08 / kt:10)
;; He toa do: *md:A* = dau duong cat (theo tang), *md:u* = trai->phai nguoi nhin,
;; *md:n* = huong nhin (v > 0 = phia sau mat cat, nhin thay)
;; =====================================================================

;; Giao duong cat (v = 0, 0 <= u <= L) voi cac doan tren lays. perp: chi doan cat cheo (> 45 do)
(defun mc:cross (recs lays perp L / r a b)
  (foreach rr recs
    (if (and (= (car rr) "SEG") (member (cadddr rr) lays))
      (progn
        (setq a (md:uv (cadr rr)) b (md:uv (caddr rr)))
        (if (and (<= (* (cadr a) (cadr b)) 0.0) (/= (cadr a) (cadr b))
                 (or (not perp) (> (abs (- (cadr a) (cadr b))) (abs (- (car a) (car b))))))
          (setq r (cons (+ (car a) (* (- (car b) (car a)) (/ (cadr a) (- (cadr a) (cadr b))))) r))))))
  (vl-remove-if '(lambda (u) (or (< u -1.0) (> u (+ L 1.0)))) (th:uniq r 2.0)))

;; Gom diem cat lien tiep (cach nhau <= tmax) thanh 1 doan tuong (tuong 2 lop, net tim tuong... van la 1 tuong)
(defun mc:pairs (us tmax / r g)
  (foreach u us
    (if (and g (<= (- u (last g)) tmax)) (setq g (append g (list u)))
      (progn (if (cdr g) (setq r (cons (list (car g) (last g)) r))) (setq g (list u)))))
  (if (cdr g) (setq r (cons (list (car g) (last g)) r)))
  (reverse r))

;; Gom diem gan nhau (<= d) -> list tam
(defun mc:cluster (us d / r g)
  (foreach u us
    (if (and g (<= (- u (last g)) d)) (setq g (append g (list u)))
      (progn (if g (setq r (cons g r))) (setq g (list u)))))
  (if g (setq r (cons g r)))
  (mapcar '(lambda (l) (/ (apply '+ l) (length l))) (reverse r)))

(defun mc:inwall (u walls) (vl-some '(lambda (w) (and (>= u (- (car w) 1.0)) (<= u (+ (cadr w) 1.0)))) walls))

;; Cua nhin thay phia sau: trong moi khoang giua 2 tuong cat, tim tuong song song gan nhat phia sau,
;; khe ho tren tuong do = cua di (G-Manh) / cua so (G-Nho). Tra ve ((u1 u2 kieu) ...)
(defun mc:beyond (recs walls L / wl par a b r lo hi cand vn band gl kinh)
  (setq wl (mapcar 'strcase (list (th:get "LAY_TUONG") (th:get "LAY_COT"))))
  (foreach rr recs
    (if (= (car rr) "SEG")
      (progn
        (setq a (md:uv (cadr rr)) b (md:uv (caddr rr)))
        (if (and (< (abs (- (cadr a) (cadr b))) 2.0) (> (cadr a) 50.0))
          (setq par (cons (list (min (car a) (car b)) (max (car a) (car b)) (cadr a) (cadddr rr)) par))))))
  (setq lo 0.0)
  (foreach w (append walls (list (list L L)))
    (setq hi (car w))
    (if (> (- hi lo) 600.0)
      (progn
        (setq cand (vl-remove-if-not '(lambda (s) (and (member (cadddr s) wl) (> (cadr s) (+ lo 5)) (< (car s) (- hi 5)))) par))
        (if cand
          (progn
            (setq vn (apply 'min (mapcar 'caddr cand)))
            (setq band (vl-remove-if-not '(lambda (s) (<= (caddr s) (+ vn (th:get "MC_TUONG_MAX")))) cand))
            (foreach g (md:gaps (mapcar '(lambda (s) (list (max lo (car s)) (min hi (cadr s)))) band) lo hi 500.0)
              (if (and (not (and (<= (car g) (+ lo 1.0)) (>= (cadr g) (- hi 1.0)))) (<= (- (cadr g) (car g)) 4000.0))
                (setq r (cons (mc:optype recs (car g) (cadr g) vn (+ vn (th:get "MC_TUONG_MAX")) nil) r))))))))
    (setq lo (cadr w)))
  (reverse r))

;; Lo cua [g1 g2] -> (u1 u2 kieu sill cao) theo quy tac cua so / o thoang / cua di
(defun mc:optype (recs g1 g2 ta tb flip / vt)
  (if (md:winrule recs g1 g2 ta tb flip)
    (if (setq vt (md:vent g1 g2))
      (list g1 g2 "S" (caddr vt) (cadddr vt) (- (cadr vt) (car vt)))
      (list g1 g2 "S" (th:get "CUA_SO_BE") (th:get "CUA_SO_H") (- g2 g1)))
    (list g1 g2 "D" 0.0 (if (>= (- g2 g1) 1800.0) (th:get "CUA_CHINH_H") (th:get "CUA_DI_H")) (- g2 g1))))

;; Nhin thay phia sau: canh cac tuong vuong goc mat cat gan nhat (truoc tuong song song gan nhat)
(defun mc:seenwalls (recs walls L / wl par per a b lo hi cand vn r)
  (setq wl (mapcar 'strcase (list (th:get "LAY_TUONG") (th:get "LAY_COT"))))
  (foreach rr recs
    (if (and (= (car rr) "SEG") (member (cadddr rr) wl))
      (progn
        (setq a (md:uv (cadr rr)) b (md:uv (caddr rr)))
        (cond ((and (< (abs (- (cadr a) (cadr b))) 2.0) (> (cadr a) 50.0))
               (setq par (cons (list (min (car a) (car b)) (max (car a) (car b)) (cadr a)) par)))
              ((and (< (abs (- (car a) (car b))) 2.0) (> (min (cadr a) (cadr b)) 5.0))
               (setq per (cons (list (car a) (min (cadr a) (cadr b))) per)))))))
  (setq lo 0.0)
  (foreach w (append walls (list (list L L)))
    (setq hi (car w))
    (setq cand (vl-remove-if-not '(lambda (s) (and (> (cadr s) (+ lo 5)) (< (car s) (- hi 5)))) par))
    (setq vn (if cand (apply 'min (mapcar 'caddr cand)) 1e9))
    ;; 2 dau cua tuong song song gan nhat (neu nam trong khoang) cung la canh thay
    (if cand
      (foreach c (md:merge (mapcar '(lambda (s) (list (max lo (car s)) (min hi (cadr s))))
                                   (vl-remove-if-not '(lambda (s) (<= (caddr s) (+ vn (th:get "MC_TUONG_MAX")))) cand)))
        (if (> (car c) (+ lo 5.0)) (setq r (cons (car c) r)))
        (if (< (cadr c) (- hi 5.0)) (setq r (cons (cadr c) r)))))
    (foreach q per
      (if (and (> (car q) (+ lo 5.0)) (< (car q) (- hi 5.0)) (< (cadr q) (- vn 1.0)))
        (setq r (cons (car q) r))))
    (setq lo (cadr w)))
  (th:uniq r 5.0))

;; Lo cua bi cat: tuong vuong goc duong cat bi ngat dung cho duong cat (2 ben deu co dau tuong)
(defun mc:cutopen (recs walls / wl vs near far faces r vA vB t1 t2)
  (setq wl (mapcar 'strcase (list (th:get "LAY_TUONG") (th:get "LAY_COT"))))
  (foreach rr recs
    (if (and (= (car rr) "SEG") (member (cadddr rr) wl))
      (progn
        (setq t1 (md:uv (cadr rr)) t2 (md:uv (caddr rr)))
        (if (< (abs (- (car t1) (car t2))) 2.0)
          (setq vs (cons (list (car t1) (min (cadr t1) (cadr t2)) (max (cadr t1) (cadr t2))) vs))))))
  ;; dau tuong 2 ben cach duong cat <= 1500, rong lo <= 2400 (khe lon hon la hanh lang / gieng thang)
  (setq near (vl-remove-if-not '(lambda (s) (and (< (caddr s) -1.0) (> (caddr s) -1500.0) (>= (car s) 0.0) (<= (car s) *mc:L*))) vs)
        far (vl-remove-if-not '(lambda (s) (and (> (cadr s) 1.0) (< (cadr s) 1500.0) (>= (car s) 0.0) (<= (car s) *mc:L*))) vs))
  (foreach s near
    (if (vl-some '(lambda (f) (< (abs (- (car f) (car s))) 2.0)) far) (setq faces (cons (car s) faces))))
  (foreach pr (mc:pairs (th:uniq faces 2.0) (th:get "MC_TUONG_MAX"))
    (if (and (> (- (cadr pr) (car pr)) 50.0) (not (mc:inwall (/ (+ (car pr) (cadr pr)) 2.0) walls)))
      (progn
        (setq vA (apply 'max (mapcar 'caddr (vl-remove-if-not '(lambda (s) (and (>= (car s) (- (car pr) 2.0)) (<= (car s) (+ (cadr pr) 2.0)))) near)))
              vB (apply 'min (mapcar 'cadr (vl-remove-if-not '(lambda (s) (and (>= (car s) (- (car pr) 2.0)) (<= (car s) (+ (cadr pr) 2.0)))) far))))
        (if (<= (- vB vA) 2400.0)
          (setq r (cons (cons (car pr) (cons (cadr pr) (cddr (mc:optype recs vA vB (car pr) (cadr pr) T)))) r))))))
  (reverse r))

;; Doc 1 tang -> (walls doors wins beyond)
;; Doc 1 tang -> (walls doors wins beyond seen)
;;  doors / wins: (u1 u2 kieu sill cao) - chi o cho tuong bi ngat dung duong cat
(defun mc:scan (recs L / wl walls ops)
  (setq wl (mapcar 'strcase (list (th:get "LAY_TUONG") (th:get "LAY_COT"))))
  (setq walls (mc:pairs (mc:cross recs wl nil L) (th:get "MC_TUONG_MAX")) *mc:L* L)
  (setq ops (mc:cutopen recs walls))
  (list walls
        (vl-remove-if-not '(lambda (o) (= (caddr o) "D")) ops)
        (vl-remove-if-not '(lambda (o) (= (caddr o) "S")) ops)
        (mc:beyond recs walls L)
        (mc:seenwalls recs walls L)
        (vl-catch-all-apply 'mc:stair (list recs walls))))

;; ---------------------------------------------------------------------
;; CAU THANG trong mat cat. Vet bac: net song song (theo phuong nhin v) cach deu 150..350.
;; Ve thang 1 = ve co chu "1" gan dau; tong so bac = so lon nhat ghi canh thang (vd "21").
;; Tra ve (f1 f2 tong) ; f = (uDau huong soNet buoc v1 v2 bi_cat)
;; ---------------------------------------------------------------------
(defun mc:stair (recs walls / lays a b grp key fl r f1 f2 one tot uv n lst g cur)
  (setq lays (mapcar 'strcase (list (th:get "LAY_THAY") (th:get "LAY_KHUAT") (th:get "LAY_MANH") (th:get "LAY_NHO"))))
  ;; gom net bac theo khoang v
  (foreach rr recs
    (if (and (= (car rr) "SEG") (member (cadddr rr) lays))
      (progn
        (setq a (md:uv (cadr rr)) b (md:uv (caddr rr)))
        (if (and (< (abs (- (car a) (car b))) 2.0) (> (abs (- (cadr a) (cadr b))) 500.0) (< (abs (- (cadr a) (cadr b))) 1800.0))
          (progn
            (setq key (list (min (cadr a) (cadr b)) (max (cadr a) (cadr b))))
            (setq g (vl-some '(lambda (x) (if (and (equal (car (car x)) (car key) 30.0) (equal (cadr (car x)) (cadr key) 30.0)) x)) grp))
            (if g (setq grp (subst (list (car g) (cons (car a) (cadr g))) g grp))
                  (setq grp (cons (list key (list (car a))) grp))))))))
  ;; tach thanh ve thang (khoang cach deu 150..350, >= 4 net)
  (foreach x grp
    (setq lst (th:uniq (cadr x) 5.0) cur nil)
    (foreach u lst
      (if (and cur (<= 150.0 (- u (last cur)) 350.0)) (setq cur (append cur (list u)))
        (progn (if (>= (length cur) 4) (setq fl (cons (list cur (car x)) fl))) (setq cur (list u)))))
    (if (>= (length cur) 4) (setq fl (cons (list cur (car x)) fl))))
  (setq fl (mapcar '(lambda (x) (list (car x) (car (cadr x)) (cadr (cadr x)))) fl))
  ;; ve bi cat (v1 < 0 < v2) va ve nhin thay gan nhat chong len
  (setq f1 (vl-some '(lambda (x) (if (and (< (cadr x) 0.0) (> (caddr x) 0.0)) x)) fl))
  (if f1
    (progn
      (foreach x fl
        (if (and (> (cadr x) 0.0)
                 (> (- (min (last (car x)) (last (car f1))) (max (car (car x)) (car (car f1)))) 500.0)
                 (or (null f2) (< (cadr x) (cadr f2))))
          (setq f2 x)))
      ;; chu "1" va so bac lon nhat
      (foreach rr recs
        (if (= (car rr) "TXT")
          (progn
            (setq uv (md:uv (cadr rr)) n (atoi (caddr rr)))
            (if (and (> n 0) (= (itoa n) (vl-string-trim " " (caddr rr)))
                     (> (car uv) (- (car (car f1)) 800.0)) (< (car uv) (+ (last (car f1)) 800.0))
                     (> (cadr uv) (- (cadr f1) 800.0)) (< (cadr uv) (+ (if f2 (caddr f2) (caddr f1)) 800.0)))
              (progn
                (if (= n 1) (setq one uv))
                (if (or (null tot) (> n tot)) (setq tot n)))))))
      ;; ve nao co chu "1" la ve 1
      (if (and f2 one (>= (cadr one) (- (cadr f2) 100.0)) (<= (cadr one) (+ (caddr f2) 100.0)))
        (setq r (list (mc:fl f2 one walls nil) (mc:fl f1 nil walls T) tot))
        (setq r (list (mc:fl f1 one walls T) (if f2 (mc:fl f2 nil walls nil)) tot)))
      ;; ve 2 bat dau o dau chieu nghi = cuoi ve 1, di nguoc lai
      (if (cadr r)
        (setq r (list (car r)
                      (list (+ (car (car r)) (* (cadr (car r)) (- (caddr (car r)) 1) (cadddr (car r))))
                            (- (cadr (car r))) (caddr (cadr r)) (cadddr (cadr r)) (nth 4 (cadr r)) (nth 5 (cadr r)) (nth 6 (cadr r)))
                      (caddr r))))))
  r)

;; 1 ve -> (uDau huong soNet buoc v1 v2 bi_cat). one = vi tri chu "1" (chon dau gan chu)
(defun mc:fl (x one walls cut / us a b st T0 dw)
  (setq us (car x) a (car us) b (last us) T0 (/ (- b a) (1- (length us))))
  (cond
    (one (setq st (if (< (abs (- (car one) a)) (abs (- (car one) b))) a b)))
    (t ;; khong co chu: dau xa tuong cat hon la dau bat dau (chieu nghi sat tuong)
     (setq dw (lambda (u) (apply 'min (mapcar '(lambda (w) (min (abs (- u (car w))) (abs (- u (cadr w))))) walls))))
     (setq st (if (> (dw a) (dw b)) a b))))
  (list st (if (= st a) 1.0 -1.0) (length us) T0 (cadr x) (caddr x) cut))

;; Ve bi cat: bac (G-Cat + ANSI31) + ban thang (G-Betong). uA zA = chan ve, n bac cao R, buoc T, huong s
;; zEnd = cao do dinh ve; uW = mep xa chieu nghi (nil = khong co chieu nghi)
(defun mc:flcut (uA s n T0 R zA uW tk / k uk e h uE zE uI uF pts)
  (setq k 0 uE (+ uA (* s (1- n) T0)) zE (+ zA (* n R)) h (* tk (sqrt (+ 1.0 (expt (/ R T0) 2.0)))))
  (repeat (1- n)
    (setq uk (+ uA (* s k T0)))
    (setq e (th:pl (list (list (md:X uk) (md:Y (+ zA (* k R)))) (list (md:X uk) (md:Y (+ zA (* (1+ k) R))))
                         (list (md:X (+ uk (* s T0))) (md:Y (+ zA (* (1+ k) R))))) T (th:lay "LAY_TUONG")))
    (mc:hat e (th:get "HATCH_TUONG") 10.0 "ANSI31")
    (setq k (1+ k)))
  (setq uI (+ uA (* s (/ (* (- (* n R) tk) T0) R)) (* s (/ (* h T0) R)))
        uF (+ uA (* s (/ (* h T0) R))))
  (if uW
    (setq pts (list (list uA zA) (list uE (- zE R)) (list uE zE) (list uW zE) (list uW (- zE tk)) (list uI (- zE tk)) (list uF zA)))
    (setq pts (list (list uA zA) (list uE (- zE R)) (list uE zE) (list uE (- (+ zA (* (1- n) R)) h)) (list uA (- zA h)))))
  (setq e (th:pl (mapcar '(lambda (p) (list (md:X (car p)) (md:Y (cadr p)))) pts) T (th:lay "LAY_COT")))
  (mc:hat e (th:get "HATCH_BT") 10.0 "AR-CONC")
  uE)

;; Ve nhin thay: bac G-Thay + net day ban thang
(defun mc:flseen (uA s n T0 R zA tk / k pts h)
  (setq k 0 pts (list (list uA zA)) h (* tk (sqrt (+ 1.0 (expt (/ R T0) 2.0)))))
  (repeat (1- n)
    (setq pts (append pts (list (list (+ uA (* s k T0)) (+ zA (* (1+ k) R))) (list (+ uA (* s (1+ k) T0)) (+ zA (* (1+ k) R))))) k (1+ k)))
  (setq pts (append pts (list (list (+ uA (* s (1- n) T0)) (+ zA (* n R))))))
  (th:pl (mapcar '(lambda (p) (list (md:X (car p)) (md:Y (cadr p)))) pts) nil (th:lay "LAY_THAY"))
  (th:line (list (md:X (+ uA (* s (/ (* h T0) R)))) (md:Y zA))
           (list (md:X (+ uA (* s (1- n) T0))) (md:Y (- (+ zA (* (1- n) R)) h))) (th:lay "LAY_THAY")))

;; mep tuong gan nhat tinh tu u theo huong s
(defun mc:wallface (u s walls / r)
  (foreach w walls
    (if (> s 0) (if (and (>= (car w) (- u 1.0)) (or (null r) (< (car w) r))) (setq r (car w)))
                (if (and (<= (cadr w) (+ u 1.0)) (or (null r) (> (cadr w) r))) (setq r (cadr w)))))
  r)

;; Ve thang cua 1 tang; tra ve khoang lo san (a b) o cao do ztop hoac nil
(defun mc:drawstair (st walls z ztop H tk first / f1 f2 tot n1 n2 R1 R2 zL uE uW)
  (setq f1 (car st) f2 (cadr st) tot (caddr st) n1 (caddr f1) n2 (if f2 (caddr f2) n1))
  (setq R1 (/ H (if tot (float tot) (float (+ n1 n2)))) zL (+ z (* n1 R1))
        R2 (/ (- ztop zL) (float (if tot (max 1 (- tot n1)) n2))))
  (setq uE (+ (car f1) (* (cadr f1) (1- n1) (cadddr f1))) uW (mc:wallface uE (cadr f1) walls))
  (if (nth 6 f1)
    (progn
      (mc:flcut (car f1) (cadr f1) n1 (cadddr f1) R1 z uW tk)
      (if first (mc:bt (min (car f1) (+ (car f1) (* (cadr f1) 220.0))) -300.0 (max (car f1) (+ (car f1) (* (cadr f1) 220.0))) 0.0)))
    (progn
      (mc:flseen (car f1) (cadr f1) n1 (cadddr f1) R1 z tk)
      (if uW (mc:bt (min uE uW) (- zL tk) (max uE uW) zL))))
  (if f2
    (if (nth 6 f2)
      (mc:flcut (car f2) (cadr f2) (fix (+ 0.5 (/ (- ztop zL) R2))) (cadddr f2) R2 zL nil tk)
      (mc:flseen (car f2) (cadr f2) (max 2 (fix (+ 0.5 (/ (- ztop zL) R2)))) (cadddr f2) R2 zL tk)))
  (if uW (list (min (car f1) uW) (max (car f1) uW))))

;; Hatch 1 vien, ti le theo mau (mau ve o 1:60). Mau thieu -> dung mau du phong
(defun mc:hat (e pat sc alt / h)
  (setq h (vl-catch-all-apply 'vla-AddHatch (list (th:ms) acHatchPatternTypePreDefined pat :vlax-true)))
  (if (and (vl-catch-all-error-p h) alt)
    (setq h (vl-catch-all-apply 'vla-AddHatch (list (th:ms) acHatchPatternTypePreDefined alt :vlax-true))
          sc (if (wcmatch alt "AR-*") 0.2 sc)))
  (if (not (vl-catch-all-error-p h))
    (progn
      (vl-catch-all-apply 'vlax-invoke (list h 'AppendOuterLoop (list (vlax-ename->vla-object e))))
      (if (/= (strcase (vla-get-PatternName h)) "SOLID")
        (vla-put-PatternScale h (* sc (/ (th:get "SCALE") 60.0))))
      (vla-put-Layer h (th:lay "LAY_HATCH"))
      (vl-catch-all-apply 'vla-Evaluate (list h)))))

;; Tuong cat: vien G-Cat + ANSI31
(defun mc:wall (u1 z1 u2 z2 / e)
  (if (and (> (- u2 u1) 1.0) (> (- z2 z1) 1.0))
    (progn
      (setq e (md:rect u1 z1 u2 z2 (th:lay "LAY_TUONG")))
      (mc:hat e (th:get "HATCH_TUONG") 10.0 "ANSI31"))))

;; Dam: rong toi thieu = TUONG_T (220). Tuong bien giu mat ngoai, tuong giua lay tim
(defun mc:beams (ws / bw r i n w c)
  (setq bw (th:get "TUONG_T") i 0 n (length ws))
  (foreach w ws
    (setq r (cons (cond ((>= (- (cadr w) (car w)) (- bw 1.0)) w)
                        ((= i 0) (list (car w) (+ (car w) bw)))
                        ((= i (1- n)) (list (- (cadr w) bw) (cadr w)))
                        (t (setq c (/ (+ (car w) (cadr w)) 2.0)) (list (- c (/ bw 2.0)) (+ c (/ bw 2.0)))))
                  r)
          i (1+ i)))
  (reverse r))

;; San co lo (void = (a b) hoac nil): tach thanh cac doan, moi doan 1 vien dam + san
(defun mc:slab (x1 x2 beams top san dam void / runs)
  (setq runs (if void (list (list x1 (car void)) (list (cadr void) x2)) (list (list x1 x2))))
  (foreach rn runs
    (if (> (- (cadr rn) (car rn)) 1.0)
      (mc:comb (car rn) (cadr rn)
               (vl-remove-if-not '(lambda (b) (and (>= (car b) (- (car rn) 1.0)) (<= (cadr b) (+ (cadr rn) 1.0)))) beams)
               top san dam))))

;; Dam + san 1 vien bo lien (mau nha a Long): dai san [xa xb] day san, duoi moi tuong co dam cao dam
(defun mc:comb (xa xb beams top san dam / bps pts d m r q e)
  (setq bps (list xa xb))
  (foreach b beams
    (foreach x (list (car b) (cadr b)) (if (and (> x xa) (< x xb)) (setq bps (cons x bps)))))
  (setq bps (th:uniq bps 1.0))
  (setq pts (list (list xa top) (list xb top)))
  (foreach sg (reverse (mapcar 'list bps (cdr bps)))
    (setq m (/ (+ (car sg) (cadr sg)) 2.0)
          d (if (vl-some '(lambda (b) (and (>= m (car b)) (<= m (cadr b)))) beams) dam san))
    (setq pts (append pts (list (list (cadr sg) (- top d)) (list (car sg) (- top d))))))
  ;; bo diem trung / thang hang
  (foreach p pts (if (not (and r (equal p (car r) 0.5))) (setq r (cons p r))))
  (setq r (reverse r) q nil)
  (setq r (append r (list (car r))))
  (setq q (list (car r)))
  (while (cddr r)
    (if (not (or (and (equal (cadr (car r)) (cadr (cadr r)) 0.5) (equal (cadr (cadr r)) (cadr (caddr r)) 0.5))
                 (and (equal (car (car r)) (car (cadr r)) 0.5) (equal (car (cadr r)) (car (caddr r)) 0.5))))
      (setq q (cons (cadr r) q)))
    (setq r (cdr r)))
  (setq q (reverse q))
  (setq e (th:pl (mapcar '(lambda (p) (list (md:X (car p)) (md:Y (cadr p)))) q) T (th:lay "LAY_COT")))
  (mc:hat e (th:get "HATCH_BT") 10.0 "AR-CONC")
  e)

;; Dam / san / lanh to be tong cat: vien G-Betong + mau be tong
(defun mc:bt (u1 z1 u2 z2 / e)
  (if (and (> (- u2 u1) 1.0) (> (- z2 z1) 1.0))
    (progn
      (setq e (md:rect u1 z1 u2 z2 (th:lay "LAY_COT")))
      (mc:hat e (th:get "HATCH_BT") 10.0 "AR-CONC"))))

;; Lop nen / dat: vien G-Cat + mau
(defun mc:lop (u1 z1 u2 z2 pat sc alt / e)
  (if (and (> (- u2 u1) 1.0) (> (- z2 z1) 1.0))
    (progn (setq e (md:rect u1 z1 u2 z2 (th:lay "LAY_TUONG"))) (mc:hat e pat sc alt))))

;; Doc cao do lon nhat tu cac moc Coskhac cua mat dung da chon
(defun mc:elevtop (ss / v r o)
  (foreach e (th:sslist ss)
    (setq o (vlax-ename->vla-object e))
    (if (and (= (vla-get-ObjectName o) "AcDbBlockReference") (= (vla-get-HasAttributes o) :vlax-true)
             (= (strcase (vla-get-EffectiveName o)) (strcase (th:get "BLK_COS"))))
      (foreach a (vlax-invoke o 'GetAttributes)
        (setq v (md:sill (vla-get-TextString a)))
        (if (and v (or (null r) (> v r))) (setq r v)))))
  r)

;; Mong tuong: block "mb gm" (tam tuong, dinh = +-0.000), khong co thi ve hinh chu nhat
(defun mc:mong (w / e o)
  (if (and (tblsearch "BLOCK" (th:get "BLK_MONG"))
           (setq e (th:ins (th:get "BLK_MONG") (list (md:X (/ (+ (car w) (cadr w)) 2.0)) (md:Y 0.0)) 1.0 0.0 (th:lay "LAY_MANH"))))
    (progn (setq o (vlax-ename->vla-object e))
           (vla-put-XScaleFactor o (/ (- (cadr w) (car w)) 220.0)))
    (mc:bt (car w) (- (th:get "MC_DAT")) (cadr w) 0.0)))

(defun c:VMCTHANG ( / hs nen mai nf i ss prev sslist p1 p2 ps d L R1 Ri recs fl plans p0 k z ztop top
                     uL uR zs dh sh zt nms axn axes ext dimx xs ttl nm et tm w a b sl fl0 ws wa lv dat x1 x2 bm vd)
  (th:begin)
  (princ "\n=== VMCTHANG - Ve mat cat tu mat bang ===")
  (if (not (th:form "mc")) (progn (princ "\nDa huy.") (exit)))
  (setq hs (th:parse-dist (th:get "MD_TANG")) nen (th:get "MD_NEN") mai (th:get "MD_MAI")
        tm (th:get "MD_TUONGMAI") nm (th:get "MC_TEN") dat (th:get "MC_DAT"))
  (setq mai (th:maikind mai))
  (if (not hs) (progn (princ "\nChua co chieu cao tang.") (exit)))
  ;; mat dung da sua: lay cao do dinh
  (setq *th:step* "doc mat dung")
  (princ "\nQuet chon MAT DUNG da ve/sua de lay cao do dinh (Enter = bo qua): ")
  (if (and (setq ss (ssget)) (setq et (mc:elevtop ss)) (= mai "Bang") (> et (apply '+ hs)))
    (progn (setq tm (th:r10 (- et (apply '+ hs))))
           (princ (strcat "\n  Mat dung: dinh " (th:fmtm et) " -> tuong chan mai cao " (rtos tm 2 0) " mm."))))
  ;; mat bang tung tang
  (setq nf (length hs) i 1 *th:step* "chon mat bang")
  (while (<= i nf)
    (princ (strcat "\nQuet chon MAT BANG TANG " (itoa i) (if (> i 1) " (Enter = giong tang duoi)" "") ": "))
    (setq ss (ssget))
    (if (and (= i 1) (null ss)) (progn (princ "\nChua chon mat bang tang 1.") (exit)))
    (if ss
      (progn
        (if (= i 1)
          (progn
            (if (not (setq p1 (getpoint "\n  Tang 1: diem DAU duong cat (ngoai nha): "))) (exit))
            (if (not (setq p2 (getpoint p1 "\n  Tang 1: diem CUOI duong cat (ngoai nha, phia ben kia): "))) (exit))
            (if (not (setq ps (getpoint p2 "\n  Pick 1 diem lech ve PHIA NHIN (phia mui ten ky hieu cat): "))) (exit))
            (setq p1 (md:pt2 (trans p1 1 0)) p2 (md:pt2 (trans p2 1 0)) ps (md:pt2 (trans ps 1 0)))
            (setq *md:u* (th:dir (angle p1 p2)) d (list (- (cadr *md:u*)) (car *md:u*)))
            (if (< (th:dot (th:sub ps p1) d) 0) (setq d (th:mul d -1.0)))
            (setq *md:u* (list (cadr d) (- (car d))) *md:n* d)
            (if (< (th:dot (th:sub p2 p1) *md:u*) 0) (setq ps p1 p1 p2 p2 ps))
            (setq L (distance p1 p2))))
        (setq Ri (getpoint (strcat "\n  Tang " (itoa i) ": pick GIAO TRUC CHUAN (vd giao truc 1 va truc A; tang nao cung pick dung giao truc nay): ")))
        (if (not Ri) (exit))
        (setq Ri (md:pt2 (trans Ri 1 0)))
        (if (= i 1) (setq R1 Ri))
        (setq prev (list (th:sslist ss) (th:add p1 (th:sub Ri R1))))))
    (setq sslist (append sslist (list prev)) i (1+ i)))
  ;; bong truc
  (setq *th:step* "doc bong truc" *md:allbub* nil)
  (foreach e (th:ssx (list '(0 . "INSERT") (cons 2 (strcat (th:get "BLK_TRUC") ",`*U*"))))
    (vl-catch-all-apply 'md:bub (list e)))
  (princ "\nDang doc mat bang...")
  (setq i 0)
  (foreach fl0 sslist
    (setq *th:step* (strcat "doc tang " (itoa (1+ i))))
    (setq *md:A* (cadr fl0) recs (md:flat (car fl0)))
    (setq fl (vl-catch-all-apply 'mc:scan (list recs L)))
    (if (vl-catch-all-error-p fl)
      (progn (princ (strcat "\n[THANG] Loi khi doc tang " (itoa (1+ i)) ": " (vl-catch-all-error-message fl))) (exit)))
    (if (not (car fl))
      (progn (princ (strcat "\nTang " (itoa (1+ i)) ": duong cat khong cat qua tuong nao (layer " (th:get "LAY_TUONG") ").")) (exit)))
    (if (= i 0)
      (setq *md:recs1* recs axes (mc:cross recs (list (strcase (th:get "LAY_TIM"))) T L)))
    (setq plans (append plans (list fl)) i (1+ i))
    (princ (strcat "\n  Tang " (itoa i) ": " (itoa (length (car fl))) " tuong, "
                   (itoa (length (cadr fl))) " cua di, " (itoa (length (caddr fl))) " cua so bi cat, "
                   (itoa (length (cadddr fl))) " cua nhin thay, " (itoa (length (nth 4 fl))) " canh tuong thay.")))
  (setq *md:A* (cadr (car sslist)) *th:step* "chon diem +-0.000")
  (setq p0 (getpoint "\nDiem dat cot +-0.000 cua mat cat (mep trai): "))
  (if (not p0) (exit))
  (setq p0 (trans p0 1 0) *md:x0* (car p0) *md:y0* (cadr p0))
  (setq uL (apply 'min (mapcar '(lambda (f) (caar (car f))) plans))
        uR (apply 'max (mapcar '(lambda (f) (cadr (last (car f)))) plans))
        *md:U0* uL k (th:k))
  (setq dh (th:get "MD_DAM") sh (th:get "MC_SAN"))
  ;; --- nen + dat (theo mau: be tong nen 100, lop lot 200, dat dap; ngoai nha via he)
  (setq *th:step* "ve nen" ws (car (car plans)))
  (setq a (cadr (car ws)) b (car (last ws)))
  (mc:lop a -100.0 b 0.0 "AR-CONC" 0.2 nil)
  (mc:lop a -300.0 b -100.0 (th:get "HATCH_LOT") 15.0 "AR-SAND")
  (mc:lop a (- dat) b -300.0 (th:get "HATCH_DAT") 10.0 "EARTH")
  ;; ngoai nha: dat + via he (-250..-150) rong 500, net thay mep tuong -150..0
  (foreach sd (list (list (- (car (car ws)) 500.0) (car (car ws))) (list (cadr (last ws)) (+ (cadr (last ws)) 500.0)))
    (mc:lop (car sd) (- dat) (cadr sd) (- (- nen) 100.0) (th:get "HATCH_DAT") 10.0 "EARTH")
    (mc:lop (car sd) (- (- nen) 100.0) (cadr sd) (- nen) "AR-CONC" 0.2 nil))
  (th:line (list (md:X (car (car ws))) (md:Y (- nen))) (list (md:X (car (car ws))) (md:Y 0.0)) (th:lay "LAY_THAY"))
  (th:line (list (md:X (cadr (last ws))) (md:Y (- nen))) (list (md:X (cadr (last ws))) (md:Y 0.0)) (th:lay "LAY_THAY"))
  (foreach w ws (mc:mong w))
  ;; --- tung tang
  (setq *th:step* "ve tang" z 0.0 i 0 zs (list (- nen) 0.0))
  (foreach fl plans
    (setq ztop (+ z (nth i hs)) ws (car fl))
    ;; tuong cat (san -> day dam) + dam
    (foreach w ws (mc:wall (car w) z (cadr w) (- ztop dh)))
    ;; dam + san: 1 vien bo lien tu mep tuong ngoai trai -> phai
    (setq wa (if (nth (1+ i) plans) (car (nth (1+ i) plans)) nil))
    (setq bm (mc:beams ws))
    (setq x1 (min (car (car bm)) (if wa (car (car wa)) 1e9))
          x2 (max (cadr (last bm)) (if wa (cadr (last wa)) -1e9)))
    ;; cau thang (ve bi cat + ve nhin thay) -> lo san o cao do tren
    (setq vd nil)
    (if (and (nth 5 fl) (not (vl-catch-all-error-p (nth 5 fl))))
      (setq vd (vl-catch-all-apply 'mc:drawstair (list (nth 5 fl) ws z ztop (nth i hs) sh (= i 0)))))
    (if (vl-catch-all-error-p vd) (progn (princ (strcat "\n[THANG] Khong ve duoc thang tang " (itoa (1+ i)) ": " (vl-catch-all-error-message vd))) (setq vd nil)))
    (mc:slab x1 x2 bm ztop sh dh vd)
    ;; cua di bi cat: khung cua G-Thay + lanh to 100 + tuong tren
    (foreach w (cadr fl)
      (setq zt (min (+ z (th:get "CUA_DI_H")) (- ztop dh 100.0)))
      (md:rect (car w) z (cadr w) zt (th:lay "LAY_THAY"))
      (mc:bt (car w) zt (cadr w) (+ zt 100.0))
      (mc:wall (car w) (+ zt 100.0) (cadr w) (- ztop dh))
      (setq zs (append zs (list zt))))
    ;; cua so bi cat: tuong duoi + kinh + lanh to + tuong tren
    (foreach w (caddr fl)
      (setq sl (+ z (nth 3 w)) zt (min (+ sl (nth 4 w)) (- ztop dh 100.0)))
      (mc:wall (car w) z (cadr w) sl)
      (md:rect (car w) sl (cadr w) zt (th:lay "LAY_KINH"))
      (mc:bt (car w) zt (cadr w) (+ zt 100.0))
      (mc:wall (car w) (+ zt 100.0) (cadr w) (- ztop dh))
      (setq zs (append zs (list sl zt))))
    ;; cua nhin thay phia sau
    (foreach g (cadddr fl)
      (if (= (caddr g) "S")
        (md:rect (- (/ (+ (car g) (cadr g)) 2.0) (/ (nth 5 g) 2.0)) (+ z (nth 3 g))
                 (+ (/ (+ (car g) (cadr g)) 2.0) (/ (nth 5 g) 2.0)) (min (+ z (nth 3 g) (nth 4 g)) (- ztop dh)) (th:lay "LAY_THAY"))
        (md:rect (car g) z (cadr g) (min (+ z (th:get "CUA_DI_H")) (- ztop dh)) (th:lay "LAY_MANH"))))
    ;; net thay: day dam ngang phia sau + canh tuong gan mat cat nhat
    (foreach g (md:gaps ws (car (car ws)) (cadr (last ws)) 1.0)
      (md:hl (car g) (cadr g) (- ztop dh) (th:lay "LAY_THAY")))
    (foreach ue (vl-remove-if '(lambda (e) (vl-some '(lambda (g) (or (< (abs (- e (car g))) 30.0) (< (abs (- e (cadr g))) 30.0)
                                                                      (and (> e (car g)) (< e (cadr g)))))
                                                     (cadddr fl)))
                              (nth 4 fl))
      (th:line (list (md:X ue) (md:Y z)) (list (md:X ue) (md:Y (- ztop dh))) (th:lay "LAY_THAY")))
    (setq zs (append zs (list (- ztop dh) ztop)))
    (setq z ztop i (1+ i)))
  (setq top z fl (last plans))
  ;; --- mai
  (setq *th:step* "ve mai")
  (cond
    ((= mai "Bang")
     (mc:wall (caar (car fl)) top (cadr (car (car fl))) (+ top tm))
     (mc:wall (car (last (car fl))) top (cadr (last (car fl))) (+ top tm))
     (setq top (+ top tm) zs (append zs (list top))))
    ((= mai "Hoi")
     (th:pl (list (list (md:X (- uL (th:get "MD_MAI_DUA"))) (md:Y top))
                  (list (md:X (/ (+ uL uR) 2.0)) (md:Y (+ top (th:get "MD_MAI_H"))))
                  (list (md:X (+ uR (th:get "MD_MAI_DUA"))) (md:Y top))) nil (th:lay "LAY_THAY"))
     (setq top (+ top (th:get "MD_MAI_H")) zs (append zs (list top)))))
  ;; --- truc + dim ngang
  (setq *th:step* "truc + dim")
  (setq ext (+ (th:rowv 2) (* k (th:get "DIM_GAP"))))
  (foreach ua axes
    (th:axisline (list (md:X ua) (- (md:Y (- dat)) ext)) (list (md:X ua) (md:Y top)))
    (if (setq axn (md:axname ua *md:recs1*)) (setq nms (cons axn nms)) (setq nms (cons "" nms)))
    (th:bubble (list (md:X ua) (- (md:Y (- dat)) ext (th:bubr))) (car nms)))
  (setq nms (reverse nms))
  (th:dimside "D" (list (list 1 (mapcar 'md:X (th:uniq (append (list uL uR) axes) 5.0)))
                        (list 2 (list (md:X uL) (md:X uR))))
              (md:Y (- dat)))
  ;; --- dim dung + cao do 2 ben + net cao do (G-Tim) ngang qua mat cat
  (setq zs (th:uniq zs 5.0) lv (th:uniq (append (list (- nen) 0.0) (th:cumz hs) (list top)) 5.0))
  (foreach zz (cdr lv)
    (th:axisline (list (- (md:X uL) 500.0 (th:rowv 3)) (md:Y zz)) (list (+ (md:X uR) 500.0 (th:rowv 3)) (md:Y zz))))
  (foreach sd '("L" "P")
    (setq dimx (if (= sd "L") (- (md:X uL) 500.0) (+ (md:X uR) 500.0)))
    (th:dimside sd (list (list 1 (mapcar 'md:Y zs)) (list 2 (mapcar 'md:Y lv))
                         (list 3 (list (md:Y (- nen)) (md:Y top))))
                dimx)
    (setq xs (if (= sd "L") (- dimx (th:rowv 3) (* k (th:get "DIM_GAP"))) (+ dimx (th:rowv 3) (* k (th:get "DIM_GAP")))))
    (md:levmarks lv dimx xs sd))
  ;; --- ten
  (setq ttl (strcat "M\U+1EB6T C\U+1EAET " (strcase nm) "-" (strcase nm)))
  (md:title ttl (/ (+ (md:X uL) (md:X uR)) 2.0) (- (md:Y (- dat)) ext (* 3.0 (th:bubr)) (* k (th:get "TXT_H_TD"))))
  (princ (strcat "\n-> Xong mat cat " (strcase nm) "-" (strcase nm) ". Cau thang, ghi chu cau tao san: bo sung tay."))
  (th:end))

;; Chuan hoa kieu mai go trong bang: B.. = Bang, H.. = Hoi, con lai = Khong
(defun th:maikind (s)
  (setq s (strcase (vl-string-trim " " (if s s ""))))
  (cond ((wcmatch s "B*") "Bang") ((wcmatch s "H*") "Hoi") (t "Khong")))

;; cao do tich luy cac tang: (h1 h1+h2 ...)
(defun th:cumz (hs / z r) (setq z 0.0) (foreach h hs (setq z (+ z h) r (cons z r))) (reverse r))

;; =====================================================================
;; 8. CAC LENH BAN SAU
;; =====================================================================
(defun th:later (nm)
  (th:init)
  (princ (strcat "\n[THANG] Lenh " nm " co trong ban tiep theo. Ban " *th:ver* " co: luoi truc, cot, tuong, cua, dim, cao do."))
  (princ))
(defun c:VMMTHANG () (th:later "VMMTHANG (mat bang mai)"))
(defun c:VCTTHANG () (th:later "VCTTHANG (cau thang)"))

;; =====================================================================
;; 8. SETUPMBMDMC - BANG THONG SO
;; =====================================================================
(defun th:tget (k) (cdr (assoc k *th:tmp*)))
(defun th:tset (k v) (setq *th:tmp* (subst (cons k v) (assoc k *th:tmp*) *th:tmp*)))
(defun th:tab (code) (assoc code (th:tabs)))

(defun th:help-lines ( / r)
  (setq r (list (strcat "BO LENH THANG - MAT BANG / MAT DUNG / MAT CAT   (" *th:ver* ")")
                ""
                "CACH NAP: APPLOAD -> chon THANG_MBMDMC.lsp (them vao Startup Suite de tu nap)."
                "Ban ve nen dung Form_cad (co san layer G-*, dim A3-N, block). Neu thieu block,"
                "lenh tu nap tu file mau khai bao o tab Chung (hoac bam Nap tu file mau o tab Block)."
                ""
                "DANH SACH LENH (ten day du / lenh tat):"))
  (foreach c *th:cmds*
    (setq r (append r (list (strcat "  " (cadr c) "  /  " (th:tget (strcat "AL_" (car c))) "   : " (caddr c))))))
  (append r
    (list ""
          "QUY TRINH MAT BANG GOI Y:"
          "  1. VLTTHANG: go khoang cach truc (vd 3600,2*3900), ten truc dau, pick goc -> truc + bong + dim lop 2, 3."
          "  2. VCOTTHANG: Truc = cot tai moi giao truc; Diem = chon tung tam cot."
          "  3. VTTHANG: Diem = chon diem tim tuong lien tiep (Dong = khep kin); Truc = chon truc de xay tuong."
          "     Moi doan tuong la 1 khoi + 1 hatch rieng, tu cat goc L/T theo tuong da co, tru phan cot."
          "  4. CDTHANG / CSTHANG: chon vi tri Giua / Mep (cach mep 110...) / Tudo, chon diem tren tuong -> cat lo, ghi D1, S1..."
          "     Cua di dung block CD1C/CD2C/CD4C_THANG (1, 2, 4 canh). Chon them 1 diem ve phia mo cua, lech ve ben ban le."
          "  5. DTTHANG: quet ca mat bang -> dim 3 lop (ChiTiet = chi lop 1 khi da co dim truc tu VLTTHANG)."
          "  6. CAOTHANG: MatBang = go cao do; MatDung = pick cot +-0.000 roi pick cac diem, tu tinh cao do."
          ""
          "MAT DUNG (VMDTHANG):"
          "  Go lenh -> bang thong so mat dung hien len (chieu cao tang, cot san, mai, phao, cua...) -> sua, bam OK."
          "  Quet mat bang tung tang (Enter = giong tang duoi). Moi tang pick GOC TUONG BEN TRAI (dung ngoai nha"
          "  nhin vao, cung 1 goc tuong o moi tang, khong pick mep ban cong); tang 1 pick them GOC TUONG BEN PHAI."
          "  Pick diem +-0.000. Lenh ve: net bao tang, lo cua (theo ky hieu D1 900x2200, SILL neu co), lo gia,"
          "  ban cong (phan nho ra ngoai mat tuong tang 1), mai, truc + bong, dim, cao do 2 ben, ten mat dung."
          ""
          "MAT CAT (VMCTHANG):"
          "  Go lenh -> bang thong so mat cat (ten, chieu cao tang, dam, san, cua...) -> bam OK."
          "  1. Quet MAT DUNG da sua de lay cao do dinh (Enter = bo qua)."
          "  2. Quet mat bang tang 1, pick DIEM DAU va DIEM CUOI duong cat (2 diem ngoai nha, cat ngang qua nha),"
          "     pick 1 diem lech ve PHIA NHIN (phia mui ten ky hieu cat)."
          "  3. Pick GIAO TRUC CHUAN: 1 giao truc bat ky, vd giao truc 1 va truc A (bat diem giao)."
          "  4. Cac tang tren: quet mat bang (Enter = giong tang duoi) va pick DUNG giao truc do tren mat bang tang do."
          "     Lenh tu doi duong cat sang moi tang theo giao truc nay."
          "  5. Pick diem +-0.000 -> ve: tuong cat G-Cat + ANSI31, dam/san G-Betong, mong, nen, dat,"
          "     cua bi cat (lanh to), cua nhin thay phia sau (G-Manh / G-Nho), net cao do G-Tim, dim, cao do, ten."
          "  Cau thang va ghi chu cau tao san: bo sung tay."
          "  QUY TAC CUA: lo cua co >= 2 net song song noi 2 mep tuong (hoac hinh chu nhat giua 2 mep tuong) = cua so,"
          "  con lai = cua di. Cua so rong <= 600 = o thoang WC 600x600, day cao hon san 1800."
          "  Mat cat chi ve lo cua o cho tuong bi ngat dung duong cat (2 ben co dau tuong, lo <= 2400)."
          "  Net thay (G-Thay): day dam ngang phia sau, canh tuong gan mat cat nhat; cua di phia sau G-Manh."
          ""
          "THONG SO: moi chieu dai ky hieu / text / dim nhap o ti le 1:100, lenh tu nhan theo ti le (tab Chung)."
          "Kich thuoc cong trinh luon lam tron 10 mm. Moi doi tuong ve ByLayer, khong doi mau layer co san."
          "Thong so luu tai %APPDATA%\\THANG_MBMDMC.cfg, dung cho lan sau. Nut Mac dinh de dat lai."
          "Lenh tat: doi o tab Lenh tat roi bam Luu, co hieu luc ngay.")))

(defun th:tbl (tbl / r d first)
  (setq first T)
  (while (setq d (tblnext tbl first))
    (setq first nil)
    (if (not (wcmatch (cdr (assoc 2 d)) "`**,*|*")) (setq r (cons (cdr (assoc 2 d)) r))))
  (acad_strlsort r))

(defun th:fill (code / tab lst v k)
  (setq tab (th:tab code))
  (if (= code "hd")
    (progn (start_list "hd_list") (mapcar 'add_list (th:help-lines)) (end_list))
    (foreach it (caddr tab)
      (setq k (car it) v (th:tget k))
      (cond ((eq (caddr it) 'n) (set_tile k (rtos v 2 (if (= v (fix v)) 0 3))))
            ((eq (caddr it) 's) (set_tile k v))
            (t (setq lst (th:tbl (cond ((eq (caddr it) 'lay) "LAYER") ((eq (caddr it) 'sty) "STYLE") (t "BLOCK"))))
               (if (not (member v lst)) (setq lst (cons v lst)))
               (setq *th:pop* (cons (cons k lst) *th:pop*))
               (start_list k) (mapcar 'add_list lst) (end_list)
               (set_tile k (itoa (vl-position v lst))))))))

(defun th:read (code / v k s)
  (foreach it (caddr (th:tab code))
    (setq k (car it) s (get_tile k))
    (cond ((eq (caddr it) 'n) (if (setq v (distof s 2)) (th:tset k (float v))))
          ((eq (caddr it) 's) (th:tset k (vl-string-trim " " s)))
          (t (if (setq v (nth (atoi s) (cdr (assoc k *th:pop*)))) (th:tset k v))))))

(defun th:reset (code / def)
  (setq def (th:defaults))
  (if code
    (foreach it (caddr (th:tab code)) (th:tset (car it) (cdr (assoc (car it) def))))
    (setq *th:tmp* def)))

(defun th:dcl-write (path / f tabs)
  (setq f (open path "w") tabs (th:tabs))
  (foreach tab tabs
    (write-line (strcat "th_" (car tab) " : dialog { label = \"SETUPMBMDMC - Thong so bo lenh THANG (" *th:ver* ")\";") f)
    (write-line " : row { alignment = left; fixed_width = true;" f)
    (foreach t2 tabs
      (write-line (strcat "  : button { key = \"tab_" (car t2) "\"; label = \""
                          (if (eq t2 tab) (strcat ">> " (cadr t2) " <<") (cadr t2))
                          "\"; width = 13; fixed_width = true; }") f))
    (write-line " }" f)
    (write-line (strcat " : boxed_column { label = \"" (cadr tab) "\";") f)
    (if (= (car tab) "hd")
      (write-line "  : list_box { key = \"hd_list\"; width = 110; height = 30; }" f)
      (foreach it (caddr tab)
        (write-line (strcat "  : row { : text { label = \"" (cadr it) "\"; width = 62; fixed_width = true; } "
                            (if (member (caddr it) '(lay sty blk))
                              (strcat ": popup_list { key = \"" (car it) "\"; width = 32; fixed_width = true; }")
                              (strcat ": edit_box { key = \"" (car it) "\"; edit_width = 30; fixed_width = true; }"))
                            " }") f)))
    (if (= (car tab) "block")
      (write-line "  : button { key = \"napmau\"; label = \"Nap block / layer / dim tu file mau (tab Chung)\"; }" f))
    (if (= (car tab) "tat")
      (write-line "  : text { label = \"Lenh tat: chi chu va so, khong trung lenh CAD. Ten day du luon dung duoc.\"; }" f))
    (write-line " }" f)
    (write-line " : row { : button { key = \"md_tab\"; label = \"Mac dinh (tab nay)\"; } : button { key = \"md_all\"; label = \"Mac dinh tat ca\"; } : button { key = \"accept\"; label = \"Luu va dong\"; is_default = true; } : button { key = \"cancel\"; label = \"Huy\"; is_cancel = true; } }" f)
    (write-line "}" f))
  (close f))

;; Bang thong so rieng cho 1 lenh (tab code). OK -> luu va tra ve T
(defun th:form (code / path f tab id res)
  (th:init)
  (setq *th:tmp* *th:cfg* *th:pop* nil tab (th:tab code))
  (setq path (strcat (getvar "TEMPPREFIX") "thang_form.dcl") f (open path "w"))
  (write-line (strcat "thf : dialog { label = \"" (cadr tab) " - thong so (" *th:ver* ")\";") f)
  (write-line " : boxed_column { label = \"Kiem tra / sua thong so roi bam OK\";" f)
  (foreach it (caddr tab)
    (write-line (strcat "  : row { : text { label = \"" (cadr it) "\"; width = 52; fixed_width = true; } "
                        (if (member (caddr it) '(lay sty blk))
                          (strcat ": popup_list { key = \"" (car it) "\"; width = 26; fixed_width = true; }")
                          (strcat ": edit_box { key = \"" (car it) "\"; edit_width = 22; fixed_width = true; }"))
                        " }") f))
  (write-line " }" f)
  (write-line " : row { : button { key = \"md_tab\"; label = \"Mac dinh\"; } : button { key = \"accept\"; label = \"OK - chon mat bang\"; is_default = true; } : button { key = \"cancel\"; label = \"Huy\"; is_cancel = true; } }" f)
  (write-line "}" f)
  (close f)
  (setq id (load_dialog path))
  (if (not (new_dialog "thf" id))
    (progn (princ "\n[THANG] Loi mo bang thong so.") (setq res 0))
    (progn
      (th:fill code)
      (action_tile "md_tab" (strcat "(th:reset \"" code "\")(th:fill \"" code "\")"))
      (action_tile "accept" (strcat "(th:read \"" code "\")(done_dialog 1)"))
      (action_tile "cancel" "(done_dialog 0)")
      (setq res (start_dialog))))
  (unload_dialog id)
  (if (= res 1) (progn (setq *th:cfg* *th:tmp*) (th:save) T)))

(defun c:SETUPMBMDMC ( / path id cur res)
  (th:init)
  (setq *th:tmp* *th:cfg* *th:pop* nil)
  (setq path (strcat (getvar "TEMPPREFIX") "thang_mbmdmc.dcl"))
  (th:dcl-write path)
  (setq id (load_dialog path) cur "chung" res 2)
  (while (member res '(2 3))
    (if (not (new_dialog (strcat "th_" cur) id))
      (progn (princ "\n[THANG] Loi mo hop thoai.") (setq res 0))
      (progn
        (th:fill cur)
        (foreach t2 (th:tabs)
          (action_tile (strcat "tab_" (car t2))
                       (strcat "(if (/= \"" cur "\" \"hd\") (th:read \"" cur "\"))(setq *th:next* \"" (car t2) "\")(done_dialog 2)")))
        (action_tile "md_tab" (strcat "(th:reset \"" cur "\")(th:fill \"" cur "\")"))
        (action_tile "md_all" (strcat "(th:reset nil)(th:fill \"" cur "\")"))
        (action_tile "accept" (strcat "(if (/= \"" cur "\" \"hd\") (th:read \"" cur "\"))(done_dialog 1)"))
        (action_tile "cancel" "(done_dialog 0)")
        (if (= cur "block") (action_tile "napmau" "(th:read \"block\")(done_dialog 3)"))
        (setq res (start_dialog))
        (cond ((= res 2) (setq cur *th:next*))
              ((= res 3) (th:napmau (th:mau-path)))))))
  (unload_dialog id)
  (if (= res 1)
    (progn (setq *th:cfg* *th:tmp*) (th:save) (th:aliases) (th:dimstyle)
           (princ "\n[THANG] Da luu thong so.")))
  (princ))

;; duong dan file mau dang sua trong bang
(defun th:mau-path ( / f)
  (setq f (th:tget "FILE_MAU"))
  (or (and f (/= f "") (findfile f)) (th:findmau)))

;; =====================================================================
;; LENH TAT
;; =====================================================================
(defun th:aliases ( / al)
  (foreach c *th:cmds*
    (setq al (strcase (vl-string-trim " " (th:get (strcat "AL_" (car c))))))
    (if (and (/= al "") (snvalid al) (not (wcmatch al "*[~A-Z0-9_]*")) (/= al (strcase (cadr c))))
      (eval (list 'defun (read (strcat "C:" al)) '() (list (read (strcat "C:" (cadr c)))) '(princ))))))

;; =====================================================================
(th:load)
(th:aliases)
(princ (strcat "\n[THANG] Da nap bo lenh " *th:ver* ". Go SETUPMBMDMC (" (th:get "AL_SETUP") ") de xem thong so va huong dan."))
(princ)
