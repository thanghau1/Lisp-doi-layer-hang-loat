;;; ==========================================================================
;;; doi-layer-hang-loat.lsp  -  Doi layer hang loat va don layer thua
;;; Lenh   : DLEHL  hoac  DOILAYERHANGLOAT
;;; Chay tren: AutoCAD 2010+ va ZWCAD 2020+ (AutoLISP + ActiveX + DCL)
;;; Phien ban: v7 (2026-12-13)
;;;
;;; Chuc nang:
;;;  - Chon nhieu layer nguon -> 1 layer dich (gom) hoac go ten moi (doi ten).
;;;  - Duyet toan bo ban ve: Model, Layout, ben trong moi block (ca block long
;;;    nhau) va thuoc tinh (attribute) cua block.
;;;  - 3 che do thuoc tinh doi tuong sau khi doi:
;;;      m1: Giu nguyen thuoc tinh rieng cua doi tuong (ByLayer -> theo layer dich)
;;;      m2: Toan bo theo layer dich (dua mau/linetype/lineweight ve ByLayer)
;;;      m3: Giu lai thuoc tinh cua layer cu (chon Mau / Linetype / Lineweight)
;;;  - Nap bang doi chieu CSV (layer cu,layer moi) neu co.
;;;  - Purge layer (va block) khong dung sau khi doi.
;;;  - Co the hoan tac bang UNDO (xem thong bao cuoi lenh).
;;; ==========================================================================

(vl-load-com)

;;; ---------- Gia tri mac dinh (nho lai giua cac lan chay) ----------
(if (null *dlehl-flt*)   (setq *dlehl-flt*   "G-*"))
(if (null *dlehl-all*)   (setq *dlehl-all*   "0"))
(if (null *dlehl-mode*)  (setq *dlehl-mode*  "m1"))
(if (null *dlehl-kc*)    (setq *dlehl-kc*    "1"))
(if (null *dlehl-kl*)    (setq *dlehl-kl*    "1"))
(if (null *dlehl-kw*)    (setq *dlehl-kw*    "1"))
(if (null *dlehl-purge*) (setq *dlehl-purge* "1"))
(if (null *dlehl-blk*)   (setq *dlehl-blk*   "0"))
(if (null *dlehl-keep*)  (setq *dlehl-keep*  "1"))
(if (null *dlehl-dstname*) (setq *dlehl-dstname* ""))

;;; ---------- Tien ich ----------
(defun dlehl:doc () (vla-get-activedocument (vlax-get-acad-object)))

(defun dlehl:all-layers (/ l n)
  (vlax-for x (vla-get-layers (dlehl:doc))
    (setq n (vla-get-name x))
    (if (not (vl-string-search "|" n)) (setq l (cons n l)))
  )
  (vl-sort l '(lambda (a b) (< (strcase a) (strcase b))))
)

(defun dlehl:sys-layer-p (n) (member (strcase n) '("0" "DEFPOINTS")))

(defun dlehl:match-p (n flt)
  (and flt (/= flt "") (wcmatch (strcase n) (strcase flt)))
)

;; Tim ten layer that (khong phan biet hoa thuong) trong danh sach layer
(defun dlehl:find-layer (n / r)
  (setq n (strcase n))
  (foreach x *dl-lays* (if (= (strcase x) n) (setq r x)))
  r
)

(defun dlehl:assoc-ci (k lst / r)
  (setq k (strcase k))
  (foreach p lst (if (and (null r) (= (strcase (car p)) k)) (setq r p)))
  r
)

(defun dlehl:is-dst (k lst / r)
  (setq k (strcase k))
  (foreach p lst (if (= (strcase (cdr p)) k) (setq r T)))
  r
)

(defun dlehl:idx (s)
  (if (and s (/= s "")) (read (strcat "(" s ")")))
)

(defun dlehl:trim (s) (vl-string-trim " \t\"" s))

(defun dlehl:split (s / p r)
  (setq s (vl-string-translate ";\t" ",," s))
  (while (setq p (vl-string-search "," s))
    (setq r (cons (dlehl:trim (substr s 1 p)) r)
          s (substr s (+ p 2)))
  )
  (reverse (cons (dlehl:trim s) r))
)

(defun dlehl:show (key lst)
  (start_list key)
  (mapcar 'add_list lst)
  (end_list)
)

(defun dlehl:catch (f args) (not (vl-catch-all-error-p (vl-catch-all-apply f args))))

;;; ---------- Hop thoai DCL (tao file tam luc chay) ----------
(defun dlehl:write-dcl (/ fn h)
  (setq fn (vl-filename-mktemp "dlehl.dcl") h (open fn "w"))
  (foreach ln
    '("dlehl : dialog { label = \"Doi layer hang loat - DLEHL\";"
      " : row {"
      "  : column {"
      "   : edit_box { key = \"flt\"; label = \"Mau layer dich (vd G-*):\"; edit_width = 14; }"
      "   : toggle { key = \"all\"; label = \"Hien tat ca layer o danh sach nguon\"; }"
      "   : list_box { key = \"src\"; label = \"Layer nguon (chon nhieu):\"; multiple_select = true; height = 22; width = 34; }"
      "  }"
      "  : column {"
      "   : popup_list { key = \"dst\"; label = \"Layer dich:\"; width = 40; }"
      "   : edit_box { key = \"newname\"; label = \"Hoac ten layer moi:\"; edit_width = 24; }"
      "   : button { key = \"add\"; label = \"Them vao danh sach >>\"; }"
      "   : list_box { key = \"map\"; label = \"Danh sach doi (cu -> moi):\"; multiple_select = true; height = 14; width = 44; }"
      "   : row {"
      "    : button { key = \"del\"; label = \"Xoa dong chon\"; }"
      "    : button { key = \"csv\"; label = \"Nap CSV...\"; }"
      "   }"
      "  }"
      " }"
      " : boxed_radio_column { key = \"mode\"; label = \"Thuoc tinh doi tuong sau khi doi\";"
      "  : radio_button { key = \"m1\"; label = \"Theo layer dich, giu thuoc tinh rieng cua doi tuong\"; }"
      "  : radio_button { key = \"m2\"; label = \"Toan bo theo layer dich (dua ve ByLayer)\"; }"
      "  : radio_button { key = \"m3\"; label = \"Giu lai thuoc tinh cua layer cu:\"; }"
      "  : row {"
      "   : toggle { key = \"kc\"; label = \"Mau\"; }"
      "   : toggle { key = \"kl\"; label = \"Linetype\"; }"
      "   : toggle { key = \"kw\"; label = \"Lineweight\"; }"
      "  }"
      " }"
      " : toggle { key = \"purge\"; label = \"Xoa layer thua (khong dung) sau khi doi\"; }"
      " : toggle { key = \"keep\"; label = \"Giu lai layer theo mau dich (vd G-*) du dang rong\"; }"
      " : toggle { key = \"blk\"; label = \"Purge ca block khong dung (giup xoa them layer)\"; }"
      " : errtile { width = 60; }"
      " : row {"
      "  : button { key = \"help\"; label = \"Huong dan su dung >>\"; width = 24; fixed_width = true; }"
      "  : spacer { width = 2; }"
      "  ok_cancel;"
      " }"
      "}"
      "dlehl_help : dialog { label = \"Huong dan su dung DLEHL\";"
      " : list_box { key = \"txt\"; width = 92; height = 28; }"
      " : ok_only;"
      "}")
    (write-line ln h)
  )
  (close h)
  fn
)

;;; ---------- Xu ly trong hop thoai ----------
(defun dlehl:refresh (/ all flt mapped)
  (setq flt    (get_tile "flt")
        all    (= (get_tile "all") "1")
        mapped (mapcar '(lambda (p) (strcase (car p))) *dlehl-map*))
  (setq *dl-src*
    (vl-remove-if
      '(lambda (n)
         (or (member (strcase n) mapped)
             (dlehl:sys-layer-p n)
             (and (not all) (dlehl:match-p n flt))))
      *dl-lays*))
  (setq *dl-dst* (vl-remove-if-not '(lambda (n) (dlehl:match-p n flt)) *dl-lays*))
  (if (null *dl-dst*) (setq *dl-dst* *dl-lays*))
  (dlehl:show "src" *dl-src*)
  (dlehl:show "dst" *dl-dst*)
  (set_tile "dst"
    (itoa (dlehl:index *dlehl-dstname* *dl-dst*)))
  (dlehl:show "map" (mapcar '(lambda (p) (strcat (car p) "  ->  " (cdr p))) *dlehl-map*))
)

(defun dlehl:index (x lst / u)
  (setq u (mapcar 'strcase lst))
  (if (member (strcase x) u) (- (length u) (length (member (strcase x) u))) 0)
)

(defun dlehl:pickdst (/ n)
  (if (setq n (nth (atoi (get_tile "dst")) *dl-dst*))
    (setq *dlehl-dstname* n))
)

(setq *dlehl-guide*
  '("DLEHL - DOI LAYER HANG LOAT (AutoCAD / ZWCAD)"
    ""
    "MUC DICH: doi ten / gom nhieu layer cu vao 1 layer dich, xu ly ca doi tuong trong block,"
    "block long nhau va attribute, roi xoa cac layer thua cho ban ve gon."
    ""
    "CAC BUOC:"
    " 1. Mau layer dich (vd G-*): loc danh sach 'Layer dich' = cac layer chuan cua ban."
    "    Layer khop mau nay KHONG hien o danh sach nguon (tru khi bat 'Hien tat ca...')."
    " 2. Layer nguon: chon 1 hoac nhieu layer cu (Ctrl / Shift de chon nhieu)."
    " 3. Layer dich: chon layer co san trong o 'Layer dich', hoac go ten layer moi o 'Hoac ten layer moi'."
    " 4. Bam 'Them vao danh sach >>'. Lua chon Layer dich duoc giu nguyen de them tiep."
    "    Lam lai 2-4 cho cac nhom khac. Chon dong trong 'Danh sach doi' roi 'Xoa dong chon' de bo."
    " 5. 'Nap CSV...': nap bang doi chieu, moi dong 'layer cu,layer moi'."
    " 6. Chon che do thuoc tinh, cac tuy chon xoa layer thua, roi bam OK."
    ""
    "TRUONG HOP DOI / GOM:"
    " - Layer dich da co: doi tuong cua layer nguon chuyen sang layer do."
    " - Layer dich chua co, 1 nguon: layer nguon duoc DOI TEN."
    " - Layer dich chua co, nhieu nguon: tao layer moi (lay mau/linetype cua nguon dau tien)."
    ""
    "CHE DO THUOC TINH:"
    " - Theo layer dich, giu thuoc tinh rieng: doi tuong ByLayer theo layer dich,"
    "   doi tuong da gan mau/linetype rieng thi giu nguyen."
    " - Toan bo theo layer dich (ByLayer): dua mau, linetype, lineweight ve ByLayer het."
    " - Giu lai thuoc tinh cua layer cu: doi tuong ByLayer se duoc gan cung mau/linetype/"
    "   lineweight cua layer cu (chon Mau, Linetype, Lineweight muon giu)."
    ""
    "XOA LAYER THUA:"
    " - 'Xoa layer thua': sau khi doi se purge cac layer khong dung (3 lan)."
    " - 'Giu lai layer theo mau dich du dang rong': KHONG xoa cac layer khop mau (vd G-*)."
    "   Neu tat muc nay, moi layer khong dung deu bi xoa."
    " - 'Purge ca block khong dung': xoa them block khong dung de giai phong layer."
    " - Layer 0 va Defpoints khong bao gio bi dong toi."
    " - Neu layer van khong xoa duoc, dong lenh se bao ly do cu the."
    ""
    "LUU Y:"
    " - Luu ban ve truoc khi chay. Hoan tac: go UNDO (co the can UNDO them 1-2 lan)."
    " - Lenh: DLEHL hoac DOILAYERHANGLOAT. Huong dan day du: tai lieu 'Huong dan su dung LISP doi layer hang loat'."))

(defun dlehl:help ()
  (if (new_dialog "dlehl_help" *dl-dcl-id*)
    (progn (dlehl:show "txt" *dlehl-guide*) (start_dialog))))

(defun dlehl:modetiles ()
  (foreach k '("kc" "kl" "kw")
    (mode_tile k (if (= (get_tile "mode") "m3") 0 1))
  )
)

(defun dlehl:add (/ sel nn dst s bad)
  (setq sel (dlehl:idx (get_tile "src"))
        nn  (dlehl:trim (get_tile "newname")))
  (cond
    ((null sel) (set_tile "error" "Chua chon layer nguon."))
    ((and (/= nn "") (not (snvalid nn))) (set_tile "error" "Ten layer moi khong hop le."))
    (T
     (setq dst (if (/= nn "") (cond ((dlehl:find-layer nn)) (nn))
                              (nth (atoi (get_tile "dst")) *dl-dst*)))
     (cond
       ((null dst) (set_tile "error" "Chua co layer dich."))
       ((dlehl:assoc-ci dst *dlehl-map*)
        (set_tile "error" (strcat "Layer \"" dst "\" dang la layer nguon trong danh sach.")))
       (T
        (foreach i sel
          (setq s (nth i *dl-src*))
          (cond
            ((= (strcase s) (strcase dst)))
            ((dlehl:is-dst s *dlehl-map*) (setq bad s))
            (T (setq *dlehl-map* (append *dlehl-map* (list (cons s dst)))))
          )
        )
        (set_tile "newname" "")
        (dlehl:refresh)
        (set_tile "error"
          (if bad (strcat "Bo qua \"" bad "\" vi dang la layer dich cua dong khac.") ""))
       )
     )
    )
  )
)

(defun dlehl:del (/ sel k)
  (setq sel (dlehl:idx (get_tile "map")) k -1)
  (setq *dlehl-map*
    (vl-remove-if '(lambda (p) (member (setq k (1+ k)) sel)) *dlehl-map*))
  (dlehl:refresh)
)

(defun dlehl:save ()
  (setq *dlehl-flt*   (get_tile "flt")
        *dlehl-all*   (get_tile "all")
        *dlehl-mode*  (get_tile "mode")
        *dlehl-kc*    (get_tile "kc")
        *dlehl-kl*    (get_tile "kl")
        *dlehl-kw*    (get_tile "kw")
        *dlehl-purge* (get_tile "purge")
        *dlehl-blk*   (get_tile "blk")
        *dlehl-keep*  (get_tile "keep"))
)

(defun dlehl:accept ()
  (if (and (null *dlehl-map*) (dlehl:idx (get_tile "src"))) (dlehl:add))
  (if *dlehl-map*
    (progn (dlehl:save) (done_dialog 1))
    (if (= (get_tile "error") "")
      (set_tile "error" "Danh sach doi dang trong."))
  )
)

;; Nap bang doi chieu CSV: moi dong "layer cu,layer moi" (dau , ; hoac Tab)
(defun dlehl:csv (/ f h ln p a b n bad)
  (if (setq f (getfiled "Chon bang doi chieu (layer cu,layer moi)" "" "csv;txt" 0))
    (progn
      (setq h (open f "r") n 0 bad 0)
      (while (setq ln (read-line h))
        (setq p (dlehl:split ln))
        (if (and (>= (length p) 2)
                 (setq a (dlehl:find-layer (car p)))
                 (/= (setq b (cadr p)) "")
                 (snvalid b)
                 (/= (strcase a) (strcase b))
                 (not (dlehl:sys-layer-p a))
                 (not (dlehl:assoc-ci a *dlehl-map*))
                 (not (dlehl:is-dst a *dlehl-map*))
                 (not (dlehl:assoc-ci b *dlehl-map*)))
          (setq *dlehl-map* (append *dlehl-map* (list (cons a (cond ((dlehl:find-layer b)) (b)))))
                n (1+ n))
          (if (/= (dlehl:trim ln) "") (setq bad (1+ bad)))
        )
      )
      (close h)
      (princ (strcat "\nDLEHL: nap " (itoa n) " dong, bo qua " (itoa bad) " dong (layer cu khong co / trung / sai ten)."))
    )
  )
)

;;; ---------- Thuc hien doi layer ----------
(defun dlehl:copy-layer (srcname newname / s l)
  (setq s (vla-item *dl-layobjs* srcname)
        l (vla-add *dl-layobjs* newname))
  (if (not (dlehl:catch 'vla-put-truecolor (list l (vla-get-truecolor s))))
    (dlehl:catch 'vla-put-color (list l (vla-get-color s))))
  (foreach p '(Linetype Lineweight Plottable Description)
    (vl-catch-all-apply 'vlax-put (list l p (vlax-get s p)))
  )
  l
)

(defun dlehl:props (o src)
  (cond
    ((= *dlehl-mode* "m2")
     (dlehl:catch 'vla-put-color (list o 256))
     (dlehl:catch 'vla-put-linetype (list o "ByLayer"))
     (dlehl:catch 'vla-put-lineweight (list o -1))
    )
    ((and (= *dlehl-mode* "m3") src)
     (if (and (= *dlehl-kc* "1")
              (equal (vl-catch-all-apply 'vla-get-color (list o)) 256))
       (if (not (dlehl:catch 'vla-put-truecolor (list o (vla-get-truecolor src))))
         (dlehl:catch 'vla-put-color (list o (abs (vla-get-color src))))))
     (if (and (= *dlehl-kl* "1")
              (equal (strcase (vl-princ-to-string (vl-catch-all-apply 'vla-get-linetype (list o)))) "BYLAYER"))
       (dlehl:catch 'vla-put-linetype (list o (vla-get-linetype src))))
     (if (and (= *dlehl-kw* "1")
              (equal (vl-catch-all-apply 'vla-get-lineweight (list o)) -1))
       (dlehl:catch 'vla-put-lineweight (list o (vla-get-lineweight src))))
    )
  )
)

;; Doi layer 1 doi tuong. Voi INSERT co attribute va polyline 2D/3D/mesh (co SEQEND)
;; phai dung entmod: vla-put-layer KHONG doi layer cua SEQEND, SEQEND van giu layer cu
;; nen layer cu bao "referenced by other objects" va khong xoa/purge duoc.
(defun dlehl:setlayer (o ln / e g)
  (if (or (and (vlax-property-available-p o 'HasAttributes)
               (= (vla-get-hasattributes o) :vlax-true))
          (wcmatch (vla-get-objectname o) "AcDb2dPolyline,AcDb3dPolyline,AcDbPolyFaceMesh,AcDbPolygonMesh"))
    (progn
      (setq e (vlax-vla-object->ename o) g (entget e))
      (and (assoc 8 g)
           (entmod (subst (cons 8 ln) (assoc 8 g) g))
           (progn (entupd e) T))
    )
    (dlehl:catch 'vla-put-layer (list o ln))
  )
)

(defun dlehl:obj (o / ln m v)
  (if (and (vlax-property-available-p o 'Layer)
           (setq m (assoc (strcase (setq ln (vla-get-layer o))) *dl-proc*)))
    (progn
      (if (/= (strcase ln) (strcase (cadr m)))
        (if (dlehl:setlayer o (cadr m))
          (setq *dl-n* (1+ *dl-n*))))
      (dlehl:props o (caddr m))
    )
  )
  ;; Thuoc tinh (attribute) cua block
  (if (and (vlax-property-available-p o 'HasAttributes)
           (= (vla-get-hasattributes o) :vlax-true))
    (progn
      (setq v (vl-catch-all-apply 'vla-getattributes (list o)))
      (if (and (not (vl-catch-all-error-p v))
               (setq v (vlax-variant-value v))
               (>= (vlax-safearray-get-u-bound v 1) 0))
        (foreach a (vlax-safearray->list v) (dlehl:obj a)))
    )
  )
)

(defun dlehl:layer-count (/ n) (setq n 0) (vlax-for x *dl-layobjs* (setq n (1+ n))) n)

;; Duyet moi doi tuong cua moi block (Model, Layout, block thuong) bang ActiveX,
;; goi fn voi doi tuong (vla). Khong dung entnext tu BLOCK vi *Model_Space khong duyet duoc.
(defun dlehl:each-object (fn / b o)
  (vlax-for b (vla-get-blocks (dlehl:doc))
    (if (and (not (equal (vl-catch-all-apply 'vla-get-isxref (list b)) :vlax-true))
             (not (vl-string-search "|" (vla-get-name b))))
      (vlax-for o b (apply fn (list o)))
    )
  )
)

;; SEQEND (cua insert co attribute, polyline, mesh) con giu layer cu thi layer cu
;; khong xoa duoc, du doi tuong cha da o layer khac (vd do ban cu de lai).
;; Sua: entmod doi tuong cha qua layer 0 roi tra lai (SEQEND tu dong theo cha).
(defun dlehl:fix-seqend (names / cnt)
  (setq cnt 0)
  (dlehl:each-object
    '(lambda (o / e s g pg pl lk)
       (if (or (and (vlax-property-available-p o 'HasAttributes)
                    (= (vla-get-hasattributes o) :vlax-true))
               (wcmatch (vla-get-objectname o)
                        "AcDb2dPolyline,AcDb3dPolyline,AcDbPolyFaceMesh,AcDbPolygonMesh"))
         (progn
           (setq e (vlax-vla-object->ename o) s (entnext e))
           (while (and s (member (cdr (assoc 0 (entget s))) '("ATTRIB" "VERTEX")))
             (setq s (entnext s)))
           (if (and s
                    (= (cdr (assoc 0 (setq g (entget s)))) "SEQEND")
                    (member (strcase (cdr (assoc 8 g))) names))
             (progn
               (setq pg (entget e) pl (cdr (assoc 8 pg)) lk (tblsearch "LAYER" pl))
               (if (and lk (= 0 (logand 4 (cdr (assoc 70 lk)))))
                 (progn
                   (entmod (subst (cons 8 "0") (assoc 8 pg) pg))
                   (setq pg (entget e))
                   (entmod (subst (cons 8 pl) (assoc 8 pg) pg))
                   (entupd e)
                   (setq cnt (1+ cnt)))))))
       )))
  cnt
)

;; Viewport (layout) giu layer trong danh sach "dong bang trong viewport" (nhom 331)
(defun dlehl:fix-vports (names / cnt)
  (setq cnt 0)
  (dlehl:each-object
    '(lambda (o / g g2)
       (if (= (vla-get-objectname o) "AcDbViewport")
         (progn
           (setq g (entget (vlax-vla-object->ename o)))
           (setq g2 (vl-remove-if
                      '(lambda (p)
                         (and (= (car p) 331)
                              (entget (cdr p))
                              (member (strcase (cdr (assoc 2 (entget (cdr p))))) names)))
                      g))
           (if (and (/= (length g2) (length g)) (entmod g2)) (setq cnt (1+ cnt)))
         )))
  )
  cnt
)

;; Thu xoa truc tiep 1 layer, tra ve thong bao loi (hoac nil neu xoa duoc)
(defun dlehl:try-delete (ln / r)
  (setq r (vl-catch-all-apply 'vla-delete (list (vla-item *dl-layobjs* ln))))
  (if (vl-catch-all-error-p r) (vl-catch-all-error-message r))
)

;; Dem doi tuong con tham chieu layer ln (ke ca SEQEND cua cha), theo block
(defun dlehl:refs (ln / r b c o)
  (vlax-for b (vla-get-blocks (dlehl:doc))
    (setq c 0)
    (vlax-for o b
      (if (and (vlax-property-available-p o 'Layer)
               (= (strcase (vla-get-layer o)) (strcase ln)))
        (setq c (1+ c))))
    (if (> c 0) (setq r (cons (strcat (vla-get-name b) ": " (itoa c)) r)))
  )
  r
)

;; Danh sach ten layer duoc phep purge: "*" hoac cac layer ngoai mau dich
(defun dlehl:purge-names (/ r n)
  (if (/= *dlehl-keep* "1")
    "*"
    (progn
      (vlax-for x *dl-layobjs*
        (setq n (vla-get-name x))
        (if (not (or (dlehl:sys-layer-p n)
                     (vl-string-search "|" n)
                     (dlehl:match-p n *dlehl-flt*)))
          (setq r (if r (strcat r "," n) n))))
      (cond (r) (""))
    )
  )
)

(defun dlehl:cleanup ()
  ;; Khoa lai cac layer da mo khoa tam
  (foreach n *dl-locked*
    (if (tblsearch "LAYER" n)
      (vl-catch-all-apply 'vla-put-lock (list (vla-item *dl-layobjs* n) :vlax-true)))
  )
  (setq *dl-locked* nil)
  (if *dl-cmdecho* (setvar "CMDECHO" *dl-cmdecho*))
  (if *dl-undo* (progn (vla-endundomark (dlehl:doc)) (setq *dl-undo* nil)))
)

(defun dlehl:run (/ doc dsts srcs lay l0 l1 left pat *error*)
  (defun *error* (msg)
    (dlehl:cleanup)
    (if (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*BREAK*,*HUY*"))
      (princ (strcat "\nDLEHL loi: " msg)))
    (princ)
  )
  (setq doc          (dlehl:doc)
        *dl-layobjs* (vla-get-layers doc)
        *dl-proc*    nil
        *dl-locked*  nil
        *dl-n*       0
        *dl-cmdecho* (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)
  (vla-startundomark doc)
  (setq *dl-undo* T)

  ;; 1. Chuan bi layer dich: doi ten (1 nguon -> ten chua co) hoac tao moi (gom)
  (foreach p *dlehl-map*
    (if (not (member (strcase (cdr p)) (mapcar 'strcase dsts)))
      (setq dsts (cons (cdr p) dsts))))
  (foreach dst dsts
    (setq srcs (mapcar 'car (vl-remove-if-not
                              '(lambda (p) (= (strcase (cdr p)) (strcase dst)))
                              *dlehl-map*)))
    (cond
      ((tblsearch "LAYER" dst)
       (foreach s srcs
         (setq *dl-proc* (cons (list (strcase s) dst (vla-item *dl-layobjs* s)) *dl-proc*))))
      ((= (length srcs) 1)
       ;; Doi ten layer: doi tuong tu theo, thuoc tinh layer giu nguyen
       (vla-put-name (vla-item *dl-layobjs* (car srcs)) dst)
       (princ (strcat "\n  Doi ten: " (car srcs) " -> " dst))
       (if (= *dlehl-mode* "m2")
         (setq *dl-proc* (cons (list (strcase dst) dst nil) *dl-proc*))))
      (T
       (dlehl:copy-layer (car srcs) dst)
       (princ (strcat "\n  Tao layer moi: " dst " (thuoc tinh lay tu " (car srcs) ")"))
       (foreach s srcs
         (setq *dl-proc* (cons (list (strcase s) dst (vla-item *dl-layobjs* s)) *dl-proc*))))
    )
  )

  ;; 2. Mo khoa tam layer nguon/dich, doi layer hien hanh neu la layer nguon
  (foreach e *dl-proc*
    (foreach n (list (car e) (cadr e))
      (if (tblsearch "LAYER" n)
        (progn
          (setq lay (vla-item *dl-layobjs* n))
          (if (= (vla-get-lock lay) :vlax-true)
            (progn
              (if (not (member (strcase n) (mapcar 'strcase *dl-locked*)))
                (setq *dl-locked* (cons (vla-get-name lay) *dl-locked*)))
              (vla-put-lock lay :vlax-false)))))))
  (if (setq lay (assoc (strcase (getvar "CLAYER")) *dl-proc*))
    (setvar "CLAYER" (cadr lay)))

  ;; 3. Duyet moi block (Model, Layout, block thuong, block long nhau)
  (vlax-for b (vla-get-blocks doc)
    (if (and (not (equal (vl-catch-all-apply 'vla-get-isxref (list b)) :vlax-true))
             (not (vl-string-search "|" (vla-get-name b))))
      (vlax-for o b (dlehl:obj o))
    )
  )

  ;; Layer nguon da xu ly xong thi khong can khoa lai
  (setq *dl-locked*
    (vl-remove-if '(lambda (n) (and (assoc (strcase n) *dl-proc*)
                                    (not (dlehl:is-dst n *dlehl-map*))))
                  *dl-locked*))

  ;; 3b. Sua SEQEND con giu layer nguon (do lan chay phien ban cu hoac vla-put-layer)
  (setq pat (dlehl:fix-seqend (mapcar '(lambda (p) (strcase (car p))) *dlehl-map*)))
  (if (> pat 0) (princ (strcat "\n  Sua " (itoa pat) " doi tuong cha con SEQEND layer cu.")))

  ;; 3c. Go layer nguon khoi danh sach dong bang trong viewport
  (setq pat (dlehl:fix-vports (mapcar '(lambda (p) (strcase (car p))) *dlehl-map*)))
  (if (> pat 0) (princ (strcat "\n  Go layer nguon khoi " (itoa pat) " viewport.")))

  ;; 4. Don layer thua
  (setq l0 (dlehl:layer-count))
  (if (= *dlehl-purge* "1")
    (repeat 3
      (if (= *dlehl-blk* "1") (command "_.-PURGE" "_B" "*" "_N"))
      (if (/= (setq pat (dlehl:purge-names)) "")
        (command "_.-PURGE" "_LA" pat "_N"))
    )
  )
  ;; Layer nguon con sot: thu xoa truc tiep de lay thong bao loi cu the
  (setq left nil)
  (foreach e *dl-proc*
    (if (and (/= (car e) (strcase (cadr e))) (tblsearch "LAYER" (car e))
             (= *dlehl-purge* "1")
             (or (/= *dlehl-keep* "1") (not (dlehl:match-p (car e) *dlehl-flt*))))
      (setq pat (dlehl:try-delete (car e)))))
  (setq l1 (dlehl:layer-count))

  ;; 5. Bao cao
  (foreach e *dl-proc*
    (if (and (/= (car e) (strcase (cadr e))) (tblsearch "LAYER" (car e)))
      (setq left (cons (car e) left))))
  (dlehl:cleanup)
  (princ (strcat "\nDLEHL: da chuyen " (itoa *dl-n*) " doi tuong sang layer dich"
                 (if (= *dlehl-purge* "1") (strcat ", xoa " (itoa (- l0 l1)) " layer thua.") ".")))
  (if (and left (= *dlehl-purge* "1"))
    (princ (strcat "\n  Chua xoa duoc (con duoc tham chieu, vd trong block khong dung hoac xref): "
                   (apply 'strcat (mapcar '(lambda (x) (strcat x " ")) left)))))
  (if (and left (= *dlehl-purge* "1"))
    (foreach x left
      (princ (strcat "\n  Layer " x " con tham chieu o: "
                     (if (setq pat (dlehl:refs x))
                       (apply 'strcat (mapcar '(lambda (y) (strcat y "; ")) pat))
                       "(khong thay doi tuong nao)")
                     (if (setq pat (dlehl:try-delete x))
                       (strcat "\n    Loi khi xoa truc tiep: " pat) "")
                     (if (assoc 360 (entget (tblobjname "LAYER" x)))
                       "\n    Layer co extension dictionary (layer override/ filter)." "")))))
  (princ "\n  Muon tra lai nhu cu: go UNDO (neu chua du thi UNDO them 1-2 lan). Nen luu ban ve truoc khi chay.")
  (princ)
)

;;; ---------- Lenh chinh ----------
(defun c:DLEHL (/ fn id st)
  (setq *dl-lays* (dlehl:all-layers)
        *dlehl-map* nil
        fn (dlehl:write-dcl)
        id (load_dialog fn)
        *dl-dcl-id* id
        st 2)
  (while (> st 1)
    (if (not (new_dialog "dlehl" id))
      (progn (princ "\nDLEHL: khong mo duoc hop thoai.") (setq st 0))
      (progn
        (set_tile "flt"   *dlehl-flt*)
        (set_tile "all"   *dlehl-all*)
        (set_tile "mode"  *dlehl-mode*)
        (set_tile "kc"    *dlehl-kc*)
        (set_tile "kl"    *dlehl-kl*)
        (set_tile "kw"    *dlehl-kw*)
        (set_tile "purge" *dlehl-purge*)
        (set_tile "blk"   *dlehl-blk*)
        (set_tile "keep"  *dlehl-keep*)
        (dlehl:refresh)
        (dlehl:modetiles)
        (action_tile "flt"    "(dlehl:refresh)")
        (action_tile "all"    "(dlehl:refresh)")
        (action_tile "mode"   "(dlehl:modetiles)")
        (action_tile "add"    "(dlehl:add)")
        (action_tile "dst"    "(dlehl:pickdst)")
        (action_tile "del"    "(dlehl:del)")
        (action_tile "csv"    "(dlehl:save) (done_dialog 3)")
        (action_tile "help"   "(dlehl:save) (done_dialog 4)")
        (action_tile "accept" "(dlehl:accept)")
        (action_tile "cancel" "(done_dialog 0)")
        (setq st (start_dialog))
        (if (= st 3) (dlehl:csv))
        (if (= st 4) (dlehl:help))
      )
    )
  )
  (unload_dialog id)
  (vl-file-delete fn)
  (if (and (= st 1) *dlehl-map*) (dlehl:run))
  (princ)
)

(defun c:DOILAYERHANGLOAT () (c:DLEHL))

(princ "\nDa nap doi-layer-hang-loat v7. Go lenh DLEHL hoac DOILAYERHANGLOAT.")
(princ)
