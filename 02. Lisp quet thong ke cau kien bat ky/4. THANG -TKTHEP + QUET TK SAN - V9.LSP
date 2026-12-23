;;; ============================================================================
;;; 4. THANG -TKTHEP + QUET TK SAN - V9.LSP (= file 4 + lenh TKQCK) - THONG KE THEP (viet lai tu TKN.LSP + TTK.LSP + TK.DCL)
;;; Chay duoc tren AutoCAD va ZWCAD. Khong can ai_utils.lsp, TK.DCL, slide.
;;;
;;;   Lenh TKS (tat: 3)    : sua thong ke thanh thep (block TK_1 ... TK_9)
;;;   Lenh TTK             : tong hop thong ke thep theo duong kinh, ve bang
;;;   Lenh CDNT            : dat chieu dai noi thep = N x duong kinh
;;;   Lenh TKSANTHANG      : QUET block rai thep san (block dong L1 L3 L4 L5 D1 D2,
;;;                          thuoc tinh KHT DKT) -> tu tao bang thong ke TK_2/TK_4/TK_5
;;;                          Quet duoc NHIEU MAT BANG (lop duoi truoc, lop tren sau):
;;;                          quy tac dat so chi tinh trong tung mat bang, xong moi sang
;;;                          mat bang tiep theo va danh so TIEP.
;;;   Lenh TKQCK (tat: TKCK): QUET CAU KIEN DA VE SAN (hien co: GIANG MONG GM...) theo layer
;;;                          -> hop thoai LOP BAO VE (mong, giang mong, cho cot, cot, dam, san, lanh to)
;;;                          -> chon vung -> in danh sach nhan dang + loi (zoom / highlight) -> xac nhan
;;;                          -> ve bang thong ke cung dinh dang TKSANTHANG (moi cau kien 1 doan, co ten + SL).
;;;                          Layer chon trong TKLAYER (4 muc TKQCK: chu, khung be tong, thep chu, thep dai).
;;;                          Chieu dai thanh chu = l - 2 x lop bao ve ; so dai = l / a (lam tron len).
;;;   Lenh TKLENH          : bang lenh tat (sua truc tiep, tu nho trong registry)
;;;   Lenh TKHELP          : huong dan su dung
;;;   Lenh TKDAU           : bat / tat chu co dau trong hop thoai
;;;   Lenh TKLAYER (TKLS)  : bang chon layer + text style cho tat ca thanh phan (cung la tab
;;;                          Layer/Style trong hop thoai setup TKSANTHANG)
;;;   Lenh TKGHEPKHUNG     : ghep cac bang thong ke vao khung ban ve (2 bang / khung)
;;;                          Nhan moi bang co block TK_1...TK_9 + net ke (LINE / PLINE)
;;;                          THU TU GHEP BANG chon trong bang setup (mac dinh: tren xuong duoi
;;;                          truoc, roi sang trai -> phai; co the doi huong va uu tien)
;;;                          Chon khung (Enter = khung mac dinh KHUNG LAM VIEC trong Form_cad.dwg)
;;;                          -> chon TEXT ten ban ve (Enter = mac dinh THONG KE THEP / thuoc tinh
;;;                          TEN cua khung) -> [Ngang/Doc] -> goc duoi-trai khung dau tien
;;;                          (Enter = khung da chon / ben phai cac bang)
;;;
;;; Block thong ke (da copy san vao ban ve) phai co cac attribute:
;;;   SH DK L1 L2 L3 DAI SL1 SLA DT TL     (TK_7 them L4 L5, block cu: L1B L3B)
;;; TK_7 (thep vai bo): L2 = thanh ngang duoi,
;;;   ben TRAI : L1 = thanh xien, L3 = thanh ngang tren
;;;   ben PHAI : L4 = thanh xien, L5 = thanh ngang tren
;;;   De trong L4/L5 (hoac bang L1/L3) = 2 ben doi xung. Dam bi ha cot 1 ben thi nhap L4, L5 rieng.
;;;   Chieu dai thanh = L1 + L2 + L3 + L4 + L5.
;;; TK_8 dai thoi (block co att L2B): chieu dai = 2xL1 + 4xL2 + 2 moc (moc theo duong kinh);
;;;   dai 8 canh do lisp cot ve: he so cua L1 doc tu xdata TKN_D8. L1B, L2B..L2D tu cap nhat.
;;;   TK_8 khong co L2B: giu nhu cu L1 + L2 + L3.
;;; TK_9 dai tron: L1 = D, L2 = moc (tu tinh), chieu dai = pi x D + 2 moc.
;;;   Block ghi kieu cu (L2 = D, L1 trong) van tinh dung va giu nguyen vi tri chu.
;;; Moc: d6=50, d8=60, d10=80, d12=100, lon hon = 8d.
;;; Don vi: chieu dai mm, DT = tong chieu dai (m), TL = khoi luong (kg).
;;; LUU Y: file chi dung ky tu ASCII (khong dau) de tranh loi ma hoa.
;;; LUU Y: AutoLISP khong phan biet hoa/thuong -> KHONG dinh nghia 2 ham chi khac nhau
;;;        ve hoa/thuong (vi du c:GBTKTHANG va c:GBTKThang) vi se goi de quy vo han.
;;; ============================================================================
(vl-load-com)

(setq *tk-lmax* 11700.0)                       ; chieu dai thanh toi da (mm)
(setq *tk-dia* '(6 8 10 12 14 16 18 20 22 25 28 30 32 36 40))
(setq *tk-app* "TKN_LAP")                      ; appid luu chieu dai goc (TK_1)
(setq *tk-keys* '("sh" "dk" "l1" "l2" "l3" "l4" "l5" "sl1" "slck"))
(if (null *tk-th*)   (setq *tk-th* 250.0))     ; chieu cao chu bang TTK
(if (null *tk-cd-g*) (setq *tk-cd-g* 0.0))     ; du phong cho CDNT
(setq *tk-over* 0)

;;; ---------------------------------------------------------------------------
;;; Tien ich chung
;;; ---------------------------------------------------------------------------
(defun tk:dbg (txt)
  (if *tk-debug* (princ (strcat "\n[TK] " txt)))
  (princ)
)

(defun tk:err (msg)
  (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
    (princ (strcat "\nLoi: " msg (if *tk-step* (strcat "  [buoc: " *tk-step* "]") ""))))
  (setq *tk-step* nil)
  (setq *tkq-defatt* nil *tkq-emp* nil *tkq-layo* nil *tkq-txtlay* nil *tkq-txtsty* nil)
  (if *tk-old-err* (setq *error* *tk-old-err*))
  (princ)
)

;; tra ve x neu x khac nil, nguoc lai tra ve def (AutoLISP "or" chi tra ve T/nil)
(defun tk:nz (x def)
  (if x x def)
)

;; chuoi -> so thuc (chap nhan dau phay), nil neu sai
(defun tk:num (s)
  (if (and s (= (type s) 'STR))
    (progn
      (setq s (vl-string-trim " " (vl-string-translate "," "." s)))
      (if (/= s "") (distof s 2))
    )
  )
)

;; danh sach attribute cua block: ((TAG . ename) ...)
(defun tk:atts (e / a ad r)
  (setq a (entnext e))
  (while (and a (setq ad (entget a)) (= (cdr (assoc 0 ad)) "ATTRIB"))
    (setq r (cons (cons (strcase (cdr (assoc 2 ad))) a) r))
    (setq a (entnext a))
  )
  r
)

(defun tk:attval (atts tag / a)
  (if (setq a (assoc tag atts))
    (cdr (assoc 1 (entget (cdr a))))
  )
)

(defun tk:setatt (a val / ad)
  (setq ad (entget a))
  (entmod (subst (cons 1 val) (assoc 1 ad) ad))
)

;; xdata luu (chieu dai goc, chieu dai da cong noi) - dung cho TK_1
(defun tk:xd-get1 (e / xd)
  (if (setq xd (assoc -3 (entget e (list *tk-app*))))
    (mapcar 'cdr (cdr (cadr xd)))
  )
)

(defun tk:xd-get (e / r)
  (setq r (vl-catch-all-apply 'tk:xd-get1 (list e)))
  (if (listp r) r nil)
)

(defun tk:xd-set (e base total)
  (regapp *tk-app*)
  (vl-catch-all-apply
    'entmod
    (list (append (entget e)
                  (list (list -3 (list *tk-app* (cons 1040 base) (cons 1040 total))))))
  )
)

;;; ---------------------------------------------------------------------------
;;; He so chieu dai noi (luu trong ban ve)
;;; ---------------------------------------------------------------------------
(defun tk:cdnt-read ()
  (cdr (assoc 40 (dictsearch (namedobjdict) "TKN_CDNT")))
)

(defun tk:cdnt-get ( / r)
  (setq r (vl-catch-all-apply 'tk:cdnt-read nil))
  (if (numberp r) r *tk-cd-g*)
)

(defun tk:cdnt-save1 (n / nod)
  (setq nod (namedobjdict))
  (if (dictsearch nod "TKN_CDNT") (dictremove nod "TKN_CDNT"))
  (dictadd nod "TKN_CDNT"
           (entmakex (list '(0 . "XRECORD") '(100 . "AcDbXrecord") (cons 40 n))))
)

(defun tk:cdnt-save (n)
  (setq *tk-cd-g* n)
  (vl-catch-all-apply 'tk:cdnt-save1 (list n))
)

;; so doan noi can them khi chieu dai goc > 11700
(defun tk:lap (base d / cd ln lm q n)
  (setq cd (tk:cdnt-get) ln (* cd d) lm *tk-lmax*)
  (cond
    ((<= cd 0) 0)
    ((<= base lm) 0)
    ((>= ln lm)
     (princ "\n  ** Chieu dai noi >= chieu dai thanh, khong tinh duoc.")
     0)
    (T
     (setq q (/ (- base lm) (- lm ln)))
     (setq n (fix q))
     (if (> (- q n) 1e-9) (1+ n) n))
  )
)

;;; ---------------------------------------------------------------------------
;;; Tinh chieu dai thanh theo kieu block
;;; ---------------------------------------------------------------------------
(defun tk:hook (dk old)
  (cond
    ((= dk 6)  50.0)
    ((= dk 8)  60.0)
    ((= dk 10) 80.0)
    ((= dk 12) 100.0)
    ((and old (> old 0)) old)
    (T (* 8.0 dk))
  )
)

;; tra ve (l1 l2 l3 chieu-dai-goc l4 l5)
;;; dai thoi TK_8: he so cua canh phang L1 (VCve cot luu trong xdata TKN_D8 ; khong co = 2, dai 6 canh)
(setq *tk-hex* nil)
(defun tk:hexk1 (e / xd)
  (if (setq xd (assoc -3 (entget e (list "TKN_D8"))))
    (cdr (assoc 1040 (cdr (cadr xd))))
  )
)
(defun tk:hexk (e / r)
  (setq r (vl-catch-all-apply 'tk:hexk1 (list e)))
  (if (and (numberp r) (> r 0)) r 2.0)
)

(defun tk:calc (n dk l1 l2 l3 l4 l5 / base)
  (setq l2 (tk:nz l2 0.0))
  (cond
    ((<= n 2) (setq base l2))                               ; TK_1, TK_2
    ((= n 3)                                                ; 2 moc theo bang
     (setq l1 (tk:hook3 dk l1) l3 l1 base (+ l1 l2 l3)))
    ((= n 7)                                                ; vai bo: L2 duoi; L1,L3 ben trai; L4,L5 ben phai
     (setq l1 (tk:nz l1 0.0) l3 (tk:nz l3 0.0)
           l4 (tk:nz l4 l1) l5 (tk:nz l5 l3)
           base (+ l1 l2 l3 l4 l5)))
    ((= n 8)                                                ; dai thoi: kxL1 + 4xL2 + 2 moc ; khong co *tk-hex* = L1+L2+L3
     (setq l1 (tk:nz l1 0.0))
     (if *tk-hex*
       (setq l3 (tk:hook dk l3)
             base (float (fix (+ 0.5 (* *tk-hex* l1) (* 4.0 l2) (* 2.0 l3)))))
       (setq l3 (tk:nz l3 0.0) base (+ l1 l2 l3))))
    ((= n 4)                                                ; L1+L2+L3
     (setq l1 (tk:nz l1 0.0) l3 (tk:nz l3 0.0) base (+ l1 l2 l3)))
    ((= n 5)                                                ; L1+L2
     (setq l1 (tk:nz l1 0.0) base (+ l1 l2)))
    ((= n 6)                                                ; dai = 2(L1+L2+L3)
     (setq l1 (tk:nz l1 0.0) l3 (tk:hook dk l3) base (* 2.0 (+ l1 l2 l3))))
    ((= n 9)                                                ; vong tron, L1 = D (nhap), L2 = moc (tu tinh), chu vi = pi*D
     (setq l1 (tk:nz l1 0.0) l2 (tk:hook dk nil) l3 0.0 base (+ (* pi l1) l2 l2)))
  )
  (list l1 l2 l3 base l4 l5)
)

;;; ---------------------------------------------------------------------------
;;; Doc du lieu 1 block thong ke
;;; ---------------------------------------------------------------------------
(defun tk:readdata (e / ed name n atts xd dai l1 l2 sl1 sla slck l4 l5 dk hk old9)
  (setq ed (entget e))
  (if (and (= (cdr (assoc 0 ed)) "INSERT")
           (member (setq name (strcase (cdr (assoc 2 ed))))
                   '("TK_1" "TK_2" "TK_3" "TK_4" "TK_5" "TK_6" "TK_7" "TK_8" "TK_9")))
    (progn
      (setq n (atoi (substr name 4)))
      (if (and (>= n 1) (<= n 9))
        (progn
          (setq atts (tk:atts e))
          (setq l2 (tk:num (tk:attval atts "L2")))
          (if (= n 1)
            (progn
              (setq dai (tk:num (tk:attval atts "DAI")))
              (setq xd (tk:xd-get e))
              (setq l2 (if (and xd dai (< (abs (- (cadr xd) dai)) 1.0))
                         (car xd)
                         dai))
            )
          )
          ;; TK_7: ben phai L4, L5 (block cu dung ten L1B, L3B)
          (if (= n 7)
            (setq l4 (tk:num (if (assoc "L4" atts) (tk:attval atts "L4") (tk:attval atts "L1B")))
                  l5 (tk:num (if (assoc "L5" atts) (tk:attval atts "L5") (tk:attval atts "L3B")))))
          (setq l1 (tk:num (tk:attval atts "L1"))
                dk (tk:num (tk:attval atts "DK")))
          ;; TK_9 ghi kieu cu (L2 = D, L1 trong hoac = moc): doi cho de tinh, ghi lai dung vi tri cu
          (if (and (= n 9) dk (> dk 0) l2)
            (progn
              (setq hk (tk:hook dk nil))
              (if (and (> l2 (+ hk 0.5)) (or (null l1) (equal l1 hk 0.5)))
                (setq old9 T hk l1 l1 l2 l2 hk))))
          (setq sl1 (tk:num (tk:attval atts "SL1")))
          (setq sla (tk:num (tk:attval atts "SLA")))
          (setq slck (if (and sl1 sla (> sl1 0)) (float (fix (+ 0.5 (/ sla sl1)))) 1.0))
          (if (or (null sl1) (<= sl1 0)) (setq sl1 1.0))
          (list (cons "n" n)
                (cons "name" name)
                (cons "atts" atts)
                (cons "sh" (tk:nz (tk:attval atts "SH") ""))
                (cons "dk" dk)
                (cons "l1" l1)
                (cons "old9" old9)
                (cons "l2" l2)
                (cons "l3" (tk:num (tk:attval atts "L3")))
                (cons "l4" l4)
                (cons "l5" l5)
                (cons "sl1" sl1)
                (cons "slck" slck))
        )
      )
    )
  )
)

;;; ---------------------------------------------------------------------------
;;; Tinh lai va ghi vao 1 block. ov = danh sach thay doi (key . gia-tri)
;;; ---------------------------------------------------------------------------
(defun tk:process (e ov / d n atts dk l1 l2 l3 l4 l5 sl1 slck sh r base lap ln total sla dt tl w a k p
                          o1 o3 nl1 nl3)
  (if (setq d (tk:readdata e))
    (progn
      ;; TK_7: neu truoc do 2 ben doi xung va chi sua L1/L3 thi L4/L5 doi theo
      (setq o1 (cdr (assoc "l1" d)) o3 (cdr (assoc "l3" d)))
      (if (and (= (cdr (assoc "n" d)) 7) ov)
        (progn
          (setq nl1 (cdr (assoc "l1" ov)) nl3 (cdr (assoc "l3" ov)))
          (if (and nl1 (null (cdr (assoc "l4" ov)))
                   (or (null (cdr (assoc "l4" d))) (equal (cdr (assoc "l4" d)) o1 0.5)))
            (setq ov (subst (cons "l4" nl1) (assoc "l4" ov) ov)))
          (if (and nl3 (null (cdr (assoc "l5" ov)))
                   (or (null (cdr (assoc "l5" d))) (equal (cdr (assoc "l5" d)) o3 0.5)))
            (setq ov (subst (cons "l5" nl3) (assoc "l5" ov) ov)))
        )
      )
      (foreach k *tk-keys*
        (if (and (cdr (assoc k ov)) (assoc k d))
          (setq d (subst (cons k (cdr (assoc k ov))) (assoc k d) d))
        )
      )
      (setq n    (cdr (assoc "n" d))
            atts (cdr (assoc "atts" d))
            sh   (cdr (assoc "sh" d))
            dk   (cdr (assoc "dk" d))
            l1   (cdr (assoc "l1" d))
            l2   (cdr (assoc "l2" d))
            l3   (cdr (assoc "l3" d))
            l4   (cdr (assoc "l4" d))
            l5   (cdr (assoc "l5" d))
            sl1  (cdr (assoc "sl1" d))
            slck (cdr (assoc "slck" d)))
      (if (or (null dk) (<= dk 0))
        (progn (princ (strcat "\n  Bo qua " (cdr (assoc "name" d)) ": thieu duong kinh DK.")) nil)
        (progn
          (setq *tk-hex* (if (and (= n 8) (assoc "L2B" atts)) (tk:hexk e) nil))
          (setq r (tk:calc n dk l1 l2 l3 l4 l5))
          (setq l1 (nth 0 r) l2 (nth 1 r) l3 (nth 2 r) base (nth 3 r) l4 (nth 4 r) l5 (nth 5 r))
          (setq lap (tk:lap base dk))
          (setq ln (* dk (tk:cdnt-get)))
          (setq total (+ base (* lap ln)))
          (if (and (> base *tk-lmax*) (<= (tk:cdnt-get) 0))
            (setq *tk-over* (1+ *tk-over*)))
          (setq sla (* sl1 slck))
          (setq dt (/ (* total sla) 1000.0))
          (setq tl (* 7850.0 (/ (* pi dk dk 1e-6) 4.0) dt))
          (setq w (list
                    (cons "SH"  sh)
                    (cons "DK"  (rtos dk 2 0))
                    (cons "L1"  (if l1 (rtos l1 2 0) ""))
                    (cons "L2"  (if (/= n 1) (rtos l2 2 0) ""))
                    (cons "L3"  (if (and l3 (/= n 9)) (rtos l3 2 0) ""))
                    (cons "DAI" (rtos total 2 0))
                    (cons "SL1" (rtos sl1 2 0))
                    (cons "SLA" (rtos sla 2 0))
                    (cons "DT"  (rtos dt 2 2))
                    (cons "TL"  (rtos tl 2 2))))
          ;; TK_7: ben phai L4, L5 (ghi them L1B, L3B cho block cu neu co)
          (if (= n 7)
            (setq w (append w (list (cons "L4" (rtos l4 2 0)) (cons "L5" (rtos l5 2 0))
                                    (cons "L1B" (rtos l4 2 0)) (cons "L3B" (rtos l5 2 0))))))
          ;; TK_8 dai thoi: cac canh con lai tu doi theo L1, L2
          (if *tk-hex*
            (setq w (append w (list (cons "L1B" (rtos l1 2 0)) (cons "L2B" (rtos l2 2 0))
                                    (cons "L2C" (rtos l2 2 0)) (cons "L2D" (rtos l2 2 0))))))
          ;; TK_9 kieu cu: L1 de trong, L2 = D
          (if (cdr (assoc "old9" d))
            (setq w (subst (cons "L1" "") (assoc "L1" w) w)
                  w (subst (cons "L2" (rtos l1 2 0)) (assoc "L2" w) w)))
          (foreach p w
            (if (setq a (assoc (car p) atts))
              (tk:setatt (cdr a) (cdr p))
            )
          )
          (if (= n 1) (tk:xd-set e base total))
          (entupd e)
          (princ (strcat "\n  " (cdr (assoc "name" d)) " [" sh "]: " (rtos total 2 0) " mm"
                         (if (> lap 0)
                           (strcat "  (goc " (rtos base 2 0) " + " (itoa lap)
                                   " moi noi x " (rtos ln 2 0) ")")
                           "")))
          T
        )
      )
    )
  )
)

;;; ---------------------------------------------------------------------------
;;; Hop thoai (DCL tu sinh ra trong thu muc tam) + nhap tren dong lenh du phong
;;; ---------------------------------------------------------------------------
(defun tk:use (n key)
  (cond
    ((null n) (if (member key '("dk" "sl1" "slck")) 1 nil))
    ((and (= key "l2") (= n 9)) nil)
    ((member key '("sh" "dk" "l2" "sl1" "slck")) 1)
    ((= key "l1") (if (member n '(4 5 6 7 8 9)) 1 nil))
    ((= key "l3") (if (member n '(4 7 8)) 1 nil))
    ((member key '("l4" "l5")) (if (= n 7) 1 nil))
  )
)

;; nhan hien thi cac loai block thong ke (dung cho lenh 3 va GTTTHANG)
(setq *tkq-typ-lbl*
  '("TK_1 - nh\\U+1EADp chi\\U+1EC1u d\\U+00E0i (L2)" "TK_2 - thanh th\\U+1EB3ng" "TK_3 - 2 m\\U+00F3c theo b\\U+1EA3ng"
    "TK_4 - th\\U+1EB3ng + 2 m\\U+1ECF (L1, L3)" "TK_5 - th\\U+1EB3ng + 1 m\\U+1ECF (L1)" "TK_6 - \\U+0111ai (2 m\\U+00F3c)"
    "TK_7 - vai b\\U+00F2" "TK_8 - \\U+0111ai thoi (2 m\\U+00F3c)" "TK_9 - v\\U+00F2ng tr\\U+00F2n"))

;; doi loai block trong hop thoai -> bat/tat cac o nhap theo loai moi
(defun tk:typ-change ( / i k)
  (setq i (atoi (get_tile "typ")))
  (setq *tkd-n* (if (> i 0) i *tkd-n0*))
  (foreach k *tk-keys* (mode_tile k (if (tk:use *tkd-n* k) 0 1)))
)

(defun tk:fmt (d k / v)
  (setq v (cdr (assoc k d)))
  (if (numberp v) (rtos v 2 2) "")
)

;; thay block thong ke e bang block TK_m (giu vi tri, ti le, layer, so lieu). Tra ve ename moi hoac nil
(defun tk:retype (e m / d ed pt sc nm vals ne xd)
  (setq nm (strcat "TK_" (itoa m)))
  (if (and (setq d (tk:readdata e)) (tkq:fc-ensure (list nm)))
    (progn
      (setq ed (entget e) pt (cdr (assoc 10 ed))
            sc (cond ((cdr (assoc 41 ed))) (1 1.0)))
      (setq vals (list (cons "SH" (cdr (assoc "sh" d)))
                       (cons "DK" (tk:fmt d "dk"))
                       (cons "L1" (tk:fmt d "l1")) (cons "L2" (tk:fmt d "l2")) (cons "L3" (tk:fmt d "l3"))
                       (cons "L4" (tk:fmt d "l4")) (cons "L5" (tk:fmt d "l5"))
                       (cons "SL1" (tk:fmt d "sl1"))
                       (cons "SLA" (rtos (* (cdr (assoc "sl1" d)) (cdr (assoc "slck" d))) 2 2))
                       (cons "DAI" (tk:fmt d "l2"))))
      ;; doi sang TK_9: D nam o L1, L2 (moc) tu tinh
      (if (= m 9)
        (setq vals (subst (cons "L1" (tk:fmt d (if (cdr (assoc "l1" d)) "l1" "l2"))) (assoc "L1" vals) vals)
              vals (subst (cons "L2" "") (assoc "L2" vals) vals)))
      (setq *tkq-layo* (cdr (assoc 8 ed)))
      (setq ne (tkq:mkins nm pt sc vals))
      (setq *tkq-layo* nil)
      (if ne
        (progn
          ;; giu xdata TKQ_TBL (de TKGHEPKHUNG van nhan ra bang)
          (setq xd (assoc -3 (entget e (list "TKQ_TBL"))))
          (if xd (vl-catch-all-apply 'entmod (list (append (entget ne) (list xd)))))
          (entdel e)
          ne))
    )
  )
)

(defun tk:dcl-write (fn / f)
  (if (setq f (tkq:fopen fn))
    (progn
      (foreach l
        '("tk_mod : dialog {"
          "  label = \"Hi\\U+1EC7u ch\\U+1EC9nh th\\U+1ED1ng k\\U+00EA th\\U+00E9p\";"
          "  : text { key = \"info\"; width = 46; }"
          "  : popup_list { label = \"Lo\\U+1EA1i block\"; key = \"typ\"; edit_width = 30; }"
          "  : boxed_column {"
          "    : edit_box { label = \"S\\U+1ED1 hi\\U+1EC7u\";                   key = \"sh\";   edit_width = 12; }"
          "    : edit_box { label = \"\\U+0110\\U+01B0\\U+1EDDng k\\U+00EDnh (mm)\";           key = \"dk\";   edit_width = 12; }"
          "    : edit_box { label = \"Chi\\U+1EC1u d\\U+00E0i L1\";              key = \"l1\";   edit_width = 12; }"
          "    : edit_box { label = \"Chi\\U+1EC1u d\\U+00E0i L2\";              key = \"l2\";   edit_width = 12; }"
          "    : edit_box { label = \"Chi\\U+1EC1u d\\U+00E0i L3\";              key = \"l3\";   edit_width = 12; }"
          "    : edit_box { label = \"Chi\\U+1EC1u d\\U+00E0i L4 (TK_7 b\\U+00EAn ph\\U+1EA3i)\"; key = \"l4\"; edit_width = 12; }"
          "    : edit_box { label = \"Chi\\U+1EC1u d\\U+00E0i L5 (TK_7 b\\U+00EAn ph\\U+1EA3i)\"; key = \"l5\"; edit_width = 12; }"
          "    : edit_box { label = \"S\\U+1ED1 l\\U+01B0\\U+1EE3ng cho 1 c\\U+1EA5u ki\\U+1EC7n\";   key = \"sl1\";  edit_width = 12; }"
          "    : edit_box { label = \"S\\U+1ED1 l\\U+01B0\\U+1EE3ng c\\U+1EA5u ki\\U+1EC7n\";         key = \"slck\"; edit_width = 12; }"
          "  }"
          "  : text { key = \"lap\"; width = 46; }"
          "  : row {"
          "    : button { key = \"accept\"; label = \"Ch\\U+1EA5p thu\\U+1EADn\"; is_default = true; fixed_width = true; width = 14; }"
          "    : button { key = \"cancel\"; label = \"H\\U+1EE7y b\\U+1ECF\"; is_cancel = true; fixed_width = true; width = 14; }"
          "  }"
          "  : text { key = \"error\"; width = 46; }"
          "}")
        (tkq:wl l f)
      )
      (close f)
      T
    )
  )
)

(defun tk:dlg-init (d n / k v s)
  (tkq:st "error" "")
  (start_list "typ")
  (add_list (tkq:u "(Gi\\U+1EEF nguy\\U+00EAn)"))
  (foreach s *tkq-typ-lbl* (add_list (tkq:u s)))
  (end_list)
  (set_tile "typ" (if d (itoa (cdr (assoc "n" d))) "0"))
  (tkq:st "lap" (strcat "Chi\\U+1EC1u d\\U+00E0i n\\U+1ED1i: " (rtos (tk:cdnt-get) 2 2)
                          " x D   (thanh t\\U+1ED1i \\U+0111a " (rtos *tk-lmax* 2 0) " mm)"))
  (tkq:st "info"
    (cond
      ((null d) (strcat "\\U+0110ang ch\\U+1ECDn " (itoa n) " block: ch\\U+1EC9 s\\U+1EEDa \\U+0111\\U+01B0\\U+1EDDng k\\U+00EDnh v\\U+00E0 s\\U+1ED1 l\\U+01B0\\U+1EE3ng."))
      ((= (cdr (assoc "n" d)) 1) "TK_1: nh\\U+1EADp chi\\U+1EC1u d\\U+00E0i thanh v\\U+00E0o \\U+00F4 L2.")
      ((= (cdr (assoc "n" d)) 7) "TK_7: L2 d\\U+01B0\\U+1EDBi; tr\\U+00E1i L1 xi\\U+00EAn, L3 tr\\U+00EAn; ph\\U+1EA3i L4 xi\\U+00EAn, L5 tr\\U+00EAn (tr\\U+1ED1ng = b\\U+1EB1ng tr\\U+00E1i).")
      ((= (cdr (assoc "n" d)) 9) "TK_9: nh\\U+1EADp \\U+0111\\U+01B0\\U+1EDDng k\\U+00EDnh v\\U+00F2ng tr\\U+00F2n D v\\U+00E0o \\U+00F4 L1 (L2 = m\\U+00F3c t\\U+1EF1 t\\U+00EDnh).")
      (T (strcat (cdr (assoc "name" d)) ": c\\U+00E1c \\U+00F4 x\\U+00E1m \\U+0111\\U+01B0\\U+1EE3c t\\U+00EDnh t\\U+1EF1 \\U+0111\\U+1ED9ng."))
    )
  )
  (foreach k *tk-keys*
    (if d
      (progn
        (setq v (cdr (assoc k d)))
        (if v (set_tile k (if (= k "sh") v (rtos v 2 2))))
      )
    )
    (mode_tile k (if (tk:use *tkd-n* k) 0 1))
  )
  (mode_tile "dk" 2)
)

(defun tk:dlg-accept ( / res bad v x)
  (tkq:st "error" "")
  (foreach k *tk-keys*
    (setq v (vl-string-trim " " (get_tile k)))
    (cond
      ((or (= v "") (not (tk:use *tkd-n* k)))
       (setq res (cons (cons k nil) res)))
      ((= k "sh")
       (setq res (cons (cons k v) res)))
      (T
       (setq x (tk:num v))
       (cond
         ((null x) (setq bad (strcat "S\\U+1ED1 li\\U+1EC7u sai \\U+1EDF m\\U+1EE5c: " k)))
         ((and (= k "dk") (not (member (fix (+ x 0.5)) *tk-dia*)))
          (setq bad "\\U+0110\\U+01B0\\U+1EDDng k\\U+00EDnh kh\\U+00F4ng \\U+0111\\U+00FAng (6 8 10 12 14 16 18 20 22 25 28 30 32 36 40)."))
         ((and (member k '("sl1" "slck")) (< x 1))
          (setq bad "S\\U+1ED1 l\\U+01B0\\U+1EE3ng ph\\U+1EA3i >= 1."))
         ((< x 0) (setq bad "Chi\\U+1EC1u d\\U+00E0i kh\\U+00F4ng \\U+0111\\U+01B0\\U+1EE3c \\U+00E2m."))
         (T
          (if (member k '("dk" "sl1" "slck")) (setq x (float (fix (+ x 0.5)))))
          (setq res (cons (cons k x) res)))
       )
      )
    )
  )
  (if bad
    (tkq:st "error" bad)
    (progn
      (setq res (cons (cons "typ" (atoi (get_tile "typ"))) res))
      (setq *tkd* res)
      (done_dialog 1))
  )
)

(defun tk:cmdline (d n / res s cur)
  (foreach k *tk-keys*
    (if (tk:use n k)
      (progn
        (setq cur (if d (cdr (assoc k d)) nil))
        (setq s (vl-string-trim " "
                  (getstring T (strcat "\n" (cdr (assoc k '(("sh" . "So hieu") ("dk" . "Duong kinh")
                                                            ("l1" . "L1") ("l2" . "L2") ("l3" . "L3")
                                                            ("l4" . "L4") ("l5" . "L5")
                                                            ("sl1" . "SL cho 1 c.k") ("slck" . "SL cau kien"))))
                                       (if cur (strcat " <" (if (= k "sh") cur (rtos cur 2 2)) ">") "")
                                       " (Enter = giu nguyen): "))))
        (setq res (cons (cons k (cond ((= s "") nil) ((= k "sh") s) (T (tk:num s)))) res))
      )
      (setq res (cons (cons k nil) res))
    )
  )
  res
)

;; tra ve danh sach thay doi, hoac nil neu Huy
(defun tk:edit-ui (d n / fn id st res)
  (setq *tkd-n* (if d (cdr (assoc "n" d)) nil))
  (setq *tkd-n0* *tkd-n*)
  (setq *tkd* nil)
  (setq fn (strcat (getvar "TEMPPREFIX") (if (wcmatch (getvar "TEMPPREFIX") "*[/\\]") "" "\\") "tkn_edit.dcl"))
  (tk:dbg (strcat "file dcl: " fn))
  (if (and fn (tk:dcl-write fn) (> (setq id (load_dialog fn)) 0) (new_dialog "tk_mod" id))
    (progn
      (tk:dbg "da mo hop thoai")
      (tk:dlg-init d n)
      (tk:dbg "da nap du lieu hop thoai")
      (action_tile "accept" "(tk:dlg-accept)")
      (action_tile "typ" "(tk:typ-change)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq st (start_dialog))
      (unload_dialog id)
      (vl-file-delete fn)
      (if (= st 1) *tkd*)
    )
    (progn
      (princ "\nKhong mo duoc hop thoai, chuyen sang nhap tren dong lenh.")
      (if fn (vl-file-delete fn))
      (tk:cmdline d n)
    )
  )
)

;;; ===========================================================================
;;; LENH 3 : sua thong ke thanh thep
;;; ===========================================================================
(defun c:TKS ( / ss n i cnt d ov e m d1 e2)
  (setq *tk-old-err* *error* *error* tk:err)
  (setq *tk-over* 0)
  (princ "\nChon cac block thong ke thep (TK_1 ... TK_9): ")
  (if (setq ss (ssget '((0 . "INSERT") (2 . "TK_*"))))
    (progn
      (setq n (sslength ss))
      (tk:dbg "da chon block")
      (setq d (if (= n 1) (tk:readdata (ssname ss 0)) nil))
      (tk:dbg "da doc attribute")
      (if (and (= n 1) (null d))
        (princ "\nBlock nay khong phai TK_1 ... TK_9.")
        (if (setq ov (tk:edit-ui d n))
          (progn
            (tk:dbg "bat dau tinh lai")
            (setq i 0 cnt 0)
            (repeat n
              (setq e (ssname ss i) m (cdr (assoc "typ" ov)))
              ;; doi loai block (neu chon loai khac loai hien tai)
              (if (and m (> m 0) (setq d1 (tk:readdata e)) (/= m (cdr (assoc "n" d1))))
                (if (setq e2 (tk:retype e m)) (setq e e2)))
              (if (tk:process e ov) (setq cnt (1+ cnt)))
              (setq i (1+ i))
            )
            (princ (strcat "\nDa cap nhat " (itoa cnt) " block."))
            (if (> *tk-over* 0)
              (princ (strcat "\n** Co " (itoa *tk-over*)
                             " thanh dai hon 11.7m nhung chua dat chieu dai noi. Dung lenh CDNT.")))
          )
        )
      )
    )
    (princ "\nKhong chon duoc block thong ke nao.")
  )
  (setq *error* *tk-old-err*)
  (princ)
)



;;; ===========================================================================
;;; LENH CDNT : chieu dai noi thep = N x duong kinh
;;; ===========================================================================
(defun c:cdnt ( / cur n ss i cnt)
  (setq *tk-old-err* *error* *error* tk:err)
  (setq *tk-over* 0)
  (setq cur (tk:cdnt-get))
  (initget 4)
  (setq n (getreal (strcat "\nNhap N de chieu dai noi = N x D (vi du 30) <"
                           (rtos cur 2 2) ">, 0 = khong noi: ")))
  (if n (progn (tk:cdnt-save n) (setq cur n)))
  (princ (strcat "\nChieu dai noi = " (rtos cur 2 2) " x D. "
                 "Khi chieu dai thanh > " (rtos *tk-lmax* 2 0)
                 " mm se tu dong cong them doan noi."))
  (princ "\nChon cac block thong ke de tinh lai (Enter = bo qua): ")
  (if (setq ss (ssget '((0 . "INSERT") (2 . "TK_*"))))
    (progn
      (setq i 0 cnt 0)
      (repeat (sslength ss)
        (if (tk:process (ssname ss i) nil) (setq cnt (1+ cnt)))
        (setq i (1+ i))
      )
      (princ (strcat "\nDa cap nhat " (itoa cnt) " block."))
    )
  )
  (setq *error* *tk-old-err*)
  (princ)
)

;;; ===========================================================================
;;; LENH TTK : tong hop thong ke thep
;;; ===========================================================================
(defun tk:pt (x y) (list x y 0.0))

(defun tk:line (p1 p2)
  (entmake (list '(0 . "LINE") (cons 10 p1) (cons 11 p2)))
)

;; just: "C" giua, "R" phai, "L" trai ; canh giua theo chieu dung
(defun tk:txt (pt str h just / hj)
  (setq hj (cond ((= just "C") 1) ((= just "R") 2) (T 0)))
  (entmake (list '(0 . "TEXT") (cons 10 pt) (cons 11 pt) (cons 40 h) (cons 1 str)
                 (cons 7 (getvar "TEXTSTYLE")) (cons 72 hj) (cons 73 2)))
)

(defun c:ttk ( / ss i e name atts dk dt lst a th p x0 y0 rh cw xs k m nr r y
                 tl tw wt ym xr3 xr4 it)
  (setq *tk-old-err* *error* *error* tk:err)
  (princ "\nChon cac block thong ke thep (Enter = tat ca): ")
  (setq ss (ssget '((0 . "INSERT") (2 . "TK_*"))))
  (if (null ss)
    (setq ss (ssget "_X" (list '(0 . "INSERT") '(2 . "TK_*") (cons 410 (getvar "CTAB")))))
  )
  (if ss
    (progn
      ;; gom theo duong kinh
      (setq i 0)
      (repeat (sslength ss)
        (setq e (ssname ss i) i (1+ i))
        (setq name (strcase (cdr (assoc 2 (entget e)))))
        (if (and (= (substr name 1 3) "TK_") (> (atoi (substr name 4)) 0))
          (progn
            (setq atts (tk:atts e))
            (setq dk (tk:num (tk:attval atts "DK")))
            (setq dt (tk:num (tk:attval atts "DT")))
            (if (and dk dt (> dk 0))
              (progn
                (setq dk (fix (+ dk 0.5)))
                (if (setq a (assoc dk lst))
                  (setq lst (subst (cons dk (+ (cdr a) dt)) a lst))
                  (setq lst (cons (cons dk dt) lst))
                )
              )
            )
          )
        )
      )
      (if (null lst)
        (princ "\nKhong tim thay block thong ke hop le (can attribute DK va DT).")
        (progn
          (setq lst (vl-sort lst '(lambda (a b) (< (car a) (car b)))))
          (initget 6)
          (setq th (getreal (strcat "\nChieu cao chu <" (rtos *tk-th* 2 0) ">: ")))
          (if th (setq *tk-th* th))
          (setq th *tk-th*)
          (initget 1)
          (setq p (trans (getpoint "\nDiem chen bang (goc tren ben trai): ") 1 0))
          (setq x0 (car p) y0 (cadr p) rh (* 3.6 th))
          (setq cw (list (* 4 th) (* 5 th) (* 10 th) (* 10 th)))
          (setq xs (list x0) k 0)
          (repeat 4
            (setq xs (append xs (list (+ (last xs) (nth k cw)))))
            (setq k (1+ k))
          )
          (setq m (length lst) nr (+ m 2))
          ;; duong ke ngang
          (setq r 0)
          (repeat (1+ nr)
            (setq y (- y0 (* r rh)))
            (tk:line (tk:pt x0 y) (tk:pt (nth 4 xs) y))
            (setq r (1+ r))
          )
          ;; duong ke dung
          (setq k 0)
          (repeat 5
            (tk:line (tk:pt (nth k xs) y0)
                     (tk:pt (nth k xs) (- y0 (* (if (= k 1) (1- nr) nr) rh))))
            (setq k (1+ k))
          )
          ;; tieu de
          (setq ym (- y0 (* 0.5 rh)))
          (tk:txt (tk:pt (+ (nth 0 xs) (* 0.5 (nth 0 cw))) ym) "STT"     th "C")
          (tk:txt (tk:pt (+ (nth 1 xs) (* 0.5 (nth 1 cw))) ym) "D (mm)"  th "C")
          (tk:txt (tk:pt (+ (nth 2 xs) (* 0.5 (nth 2 cw))) ym) "Dai (m)" th "C")
          (tk:txt (tk:pt (+ (nth 3 xs) (* 0.5 (nth 3 cw))) ym) "KL (kg)" th "C")
          ;; du lieu
          (setq xr3 (- (nth 3 xs) (* 0.5 th)) xr4 (- (nth 4 xs) (* 0.5 th)))
          (setq tl 0.0 tw 0.0 r 1)
          (princ "\n  D(mm)      Dai (m)     KL (kg)")
          (foreach it lst
            (setq ym (- y0 (* (+ r 0.5) rh)))
            (setq wt (* 0.25 pi (car it) (car it) (cdr it) 7850.0 1e-6))
            (setq tl (+ tl (cdr it)) tw (+ tw wt))
            (tk:txt (tk:pt (+ (nth 0 xs) (* 0.5 (nth 0 cw))) ym) (itoa r) th "C")
            (tk:txt (tk:pt (+ (nth 1 xs) (* 0.5 (nth 1 cw))) ym) (itoa (car it)) th "C")
            (tk:txt (tk:pt xr3 ym) (rtos (cdr it) 2 2) th "R")
            (tk:txt (tk:pt xr4 ym) (rtos wt 2 2) th "R")
            (princ (strcat "\n  " (itoa (car it)) "        " (rtos (cdr it) 2 2) "        " (rtos wt 2 2)))
            (setq r (1+ r))
          )
          ;; dong tong
          (setq ym (- y0 (* (+ m 1.5) rh)))
          (tk:txt (tk:pt (* 0.5 (+ (nth 0 xs) (nth 2 xs))) ym) "TONG CONG" th "C")
          (tk:txt (tk:pt xr3 ym) (rtos tl 2 2) th "R")
          (tk:txt (tk:pt xr4 ym) (rtos tw 2 2) th "R")
          (princ (strcat "\n  TONG: " (rtos tl 2 2) " m, " (rtos tw 2 2) " kg"))
        )
      )
    )
    (princ "\nKhong co block thong ke nao.")
  )
  (setq *error* *tk-old-err*)
  (princ)
)

;;; ===========================================================================
;;; PHAN MOI : TKSANTHANG - QUET BLOCK RAI THEP SAN -> TAO BANG THONG KE
;;;   Block nhan dang: block dong co tham so L1 L3 D1 D2 (L4 L5 leg1 leg2 neu co)
;;;   va thuoc tinh DKT (vi du %%c10a200, /g10a200, 2%%c10a200). Ten block tuy y.
;;;   Chieu dai thanh = L1 + L3 + L4 + L5 ; L4, L5 = chieu dai mo (> 0 la co mo, = 0 khong mo)
;;;   Khong mo: TK_2 | 2 mo: TK_4 (L1,L3 = mo) | 1 mo: TK_5 (L1 = mo)
;;;   So thanh = (D1+D2)/khoang rai (+1 neu bat tuy chon), 2%%c10a200 = a100
;;;   NHIEU MAT BANG: moi lan chon = 1 mat bang (lop duoi truoc, lop tren sau). Moi mat bang
;;;   gom nhom + dat ten rieng (X truoc Y... theo setup) ; so thu tu cua mat bang sau tiep noi
;;;   so cuoi cua mat bang truoc ; bang thong ke ghi lan luot mat bang 1, mat bang 2, ...
;;; ===========================================================================
;; THONG SO MAC DINH (nap lai moi lan mo CAD). Doi trong bang setup chi luu
;; cho phien lam viec hien tai (ke ca khi mo ban ve khac), tat CAD mo lai = mac dinh.
(setq *tkq-tl* 50.0      ; ti le ban ve (A3-50 -> 50)
      *tkq-rnd* 5.0      ; lam tron chieu dai (mm)
      *tkq-kbs* 1.0      ; ti le chen block TK_n trong bang (nhan them voi ti le ban ve ; 1 = binh thuong)
      *tkq-ord* 1        ; uu tien quet: 1 = phuong ngang (X) truoc ; 2 = phuong doc (Y) truoc
      *tkq-xdir* 1       ; huong ngang: 1 = Trai->Phai ; 2 = Phai->Trai
      *tkq-ydir* 1       ; huong doc: 1 = Tren->Duoi ; 2 = Duoi->Tren
      *tkq-gord* 1       ; THU TU GHEP KHUNG: 1 = tren xuong duoi truoc roi sang cot ke ; 2 = trai sang phai truoc roi xuong hang ke
      *tkq-gxdir* 1      ; ghep khung - huong ngang: 1 = Trai->Phai ; 2 = Phai->Trai
      *tkq-gydir* 1      ; ghep khung - huong doc: 1 = Tren->Duoi ; 2 = Duoi->Tren
      *tkq-one* 0        ; ghi ten cau kien: 1 = chung 1 ten cho tat ca lan quet (nho trong phien)
      *tkq-sep* 1        ; quet nhieu lan: 1 = moi lan quet 1 bang rieng ; 0 = chung 1 bang
      *tkq-split* 1      ; 1 = tu tach bang
      *tkq-maxr* 29      ; so dong toi da / bang
      *tkq-plus1* 1      ; 1 = n = D/a + 1
      *tkq-wr* 1         ; 1 = ghi lai KHT moi vao block
      *tkq-ck* 1         ; so cau kien
      *tkq-ten* "B\\U+1EA2NG TH\\U+1ED0NG K\\U+00CA TH\\U+00C9P S\\U+00C0N"
      *tkq-np* 1         ; 1 = dat ten theo phuong
      *tkq-px* ""        ; tien to thep phuong X (ngang), trong = khong co
      *tkq-py* ""        ; tien to thep phuong Y (doc), trong = khong co
      *tkq-dord* 1       ; 1 = phuong ngang (X) truoc roi doc (Y) ; 2 = nguoc lai
      *tkq-start* 1      ; so thu tu bat dau
      *tkq-cname* "SAN") ; ten cau kien ghi trong bang
(setq *tkq-app* "TKQ_TBL" *tkq-tol* 300.0 *tkq-tab* 1)
;; LAYER / TEXT STYLE: (key loai nhan mac-dinh) ; loai L = layer, S = text style
;; text style mac dinh rong = dung text style hien hanh (bang) / theo block (thuoc tinh)
(setq *tkq-ls-items*
  '(("lb" "L" "Vi\\U+1EC1n b\\U+1EA3ng" "G-Thay")
    ("lc" "L" "Ch\\U+1EEF b\\U+1EA3ng" "G-Thay")
    ("ln" "L" "N\\U+00E9t k\\U+1EBB ngang gi\\U+1EEFa c\\U+00E1c h\\U+00E0ng" "G-Others")
    ("lk" "L" "Block thanh TK_n trong b\\U+1EA3ng" "G-Thay")
    ("lt" "L" "Ch\\U+1EEF thu\\U+1ED9c t\\U+00EDnh (GTTTHANG)" "G-text")
    ("sb" "S" "Text style b\\U+1EA3ng (TKSANTHANG)" "")
    ("sg" "S" "Text style b\\U+1EA3ng g\\U+1ECDi (GBTKTHANG)" "Thang - tieu de")
    ("sa" "S" "Text style thu\\U+1ED9c t\\U+00EDnh (GTTTHANG)" "")
    ("qt" "L" "TKQCK: ch\\U+1EEF t\\U+00EAn, nh\\U+00E3n th\\U+00E9p, (l; sl)" "G-Text")
    ("qb" "L" "TKQCK: khung b\\U+00EA t\\U+00F4ng m\\U+1EB7t c\\U+1EAFt" "G-Bo2")
    ("qm" "L" "TKQCK: th\\U+00E9p ch\\U+1EE7 (ch\\U+1EA5m)" "G-Steel1")
    ("qn" "L" "TKQCK: t\\U+00EAn c\\U+1EA5u ki\\U+1EC7n (n\\U+1EBFu kh\\U+00E1c layer ch\\U+1EEF)" "G-Text")
    ("qd" "L" "TKQCK: th\\U+00E9p \\U+0111ai / gi\\U+1EB1ng" "G-Steel2")
))
(setq *tkq-ls* (mapcar '(lambda (x) (cons (car x) (cadddr x))) *tkq-ls-items*)
      *tkq-ls-tab* nil *tkq-ls-bak* nil *tkq-ls-cur* nil *tkq-pk-i* nil)
(defun tkq:ls (key) (cdr (assoc key *tkq-ls*)))
(defun tkq:ls-def (key) (cadddr (assoc key *tkq-ls-items*)))
(defun tkq:ls-set (key val) (setq *tkq-ls* (subst (cons key val) (assoc key *tkq-ls*) *tkq-ls*)))
;; MAC DINH CHO GBTKTHANG / GTTTHANG (sua tai day neu can)
(setq *tkq-gb-ten* ""          ; ten bang: rong = BANG THONG KE
      *tkq-gb-tl* 50.0         ; ti le bang thong ke mac dinh
      *tkq-gb-rows* 29         ; so dong mac dinh
      *tkq-gtt-typ* 2          ; loai thanh mac dinh (TK_2)
      *tkq-gtt-tl* 50.0        ; ti le thanh thep mac dinh
      *tkq-sty* nil *tkq-emp* nil *tkq-defatt* nil *tkq-layo* nil
      *tkq-txtlay* nil *tkq-txtsty* nil)   ; layer/style chu cua thuoc tinh khi GTTTHANG (nil = theo block)

(defun tkq:mklayer (n)
  (vl-catch-all-apply '(lambda ()
    (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord") '(100 . "AcDbLayerTableRecord")
                   (cons 2 n) '(70 . 0) '(62 . 7) '(6 . "Continuous")))))
)

;; layer theo cai dat (key trong *tkq-ls*): co san -> dung ; ten tuy chon chua co -> tu tao ;
;; ten mac dinh ma ban ve chua co -> nil (noi goi tu chon layer thay the)
(defun tkq:lay1 (key / n)
  (setq n (tkq:ls key))
  (cond
    ((tblsearch "LAYER" n) n)
    ((equal (strcase n) (strcase (tkq:ls-def key))) nil)
    (T (tkq:mklayer n) (if (tblsearch "LAYER" n) n nil)))
)

;; layer vien bang (mac dinh G-Thay)
(defun tkq:lay ()
  (tk:nz (tkq:lay1 "lb") (getvar "CLAYER"))
)

;; layer chu bang (tieu de, ten cot, ten cau kien) - mac dinh G-Thay ; khong co thi dung layer vien bang
(defun tkq:layc ()
  (tk:nz (tkq:lay1 "lc") (tkq:lay))
)

;; layer block thanh TK_n trong bang (mac dinh G-Thay)
(defun tkq:layk ()
  (tk:nz (tkq:lay1 "lk") (getvar "CLAYER"))
)

;; layer cac net ke ngang ben trong bang (mac dinh G-Others, tu tao neu chua co)
(defun tkq:lay2 ( / n)
  (setq n (tkq:ls "ln"))
  (if (null (tblsearch "LAYER" n)) (tkq:mklayer n))
  (if (tblsearch "LAYER" n) n (tkq:lay))
)

;; text style theo cai dat: ton tai -> ten ; trong / khong co -> nil
(defun tkq:sty1 (key / n)
  (setq n (tkq:ls key))
  (if (and n (/= n "") (tblsearch "STYLE" n)) n nil)
)

;; lam tron theo buoc *tkq-rnd*
(defun tkq:rd (x)
  (if (> *tkq-rnd* 0.0) (* *tkq-rnd* (fix (+ 0.5 (/ x *tkq-rnd*)))) x)
)

;; so nguyen dau tien tu vi tri i (1-based): (gia-tri . vi-tri-ke-tiep) hoac nil
(defun tkq:nextnum (s i / j k n)
  (setq j i n (strlen s))
  (while (and (<= j n) (not (wcmatch (substr s j 1) "#"))) (setq j (1+ j)))
  (if (<= j n)
    (progn
      (setq k j)
      (while (and (<= k n) (wcmatch (substr s k 1) "#")) (setq k (1+ k)))
      (cons (atoi (substr s j (- k j))) k)
    )
  )
)

;; "2%%c10a200" -> (2 10 200) ; "/g10a200" -> (1 10 200)
(defun tkq:parse (s / u p cnt r1 r2 k)
  (if (and s (= (type s) 'STR) (/= s ""))
    (progn
      (setq u (strcase s))
      (foreach k '("%%C" "/G" "\\U+00D8")
        (while (vl-string-search k u)
          (setq u (vl-string-subst "@" k u))))
      (if (setq p (vl-string-search "@" u))
        (progn
          (setq cnt (if (> p 0) (atoi (substr u 1 p)) 1))
          (if (< cnt 1) (setq cnt 1))
          (setq r1 (tkq:nextnum u (+ p 2)))
          (if r1 (setq r2 (tkq:nextnum u (cdr r1))))
          (if (and r1 r2 (> (car r1) 0) (> (car r2) 0))
            (list cnt (car r1) (car r2)))
        )
      )
    )
  )
)

;; thuoc tinh dong cua block: ((TEN . gia-tri-so) ...)
;; gia tri chuoi duoc quy ve so: "1" -> 1 ; Co/Yes/On -> 1 ; Khong/No/Off -> 0
(defun tkq:dyn (o / r v s)
  (vl-catch-all-apply
    '(lambda ()
       (if (= (vla-get-isdynamicblock o) :vlax-true)
         (foreach p (vlax-invoke o 'getdynamicblockproperties)
           (setq v (vlax-variant-value (vla-get-value p)))
           (if (= (type v) 'STR)
             (progn
               (setq s (strcase (vl-string-trim " " v)))
               (setq v (cond ((distof s 2))
                             ((member s '("YES" "CO" "ON" "TRUE")) 1.0)
                             ((member s '("NO" "KHONG" "OFF" "FALSE")) 0.0)
                             (T nil)))))
           (if (numberp v)
             (setq r (cons (cons (strcase (vla-get-propertyname p)) v) r)))))))
  r
)

;; gia tri co bao mo thu k ("1"/"2") neu block co: LEG1 / LEG_1 / MO1 / MOC1 / HOOK1 ; nil neu khong co
(defun tkq:flag (dy k / r p a)
  (foreach p '("LEG" "MOC" "MO" "HOOK")
    (foreach a (list (strcat p k) (strcat p "?" k))
      (if (and (null r) (assoc a dy)) (setq r (cdr (assoc a dy))))))
  r
)

(defun tkq:g (dy k) (tk:nz (cdr (assoc k dy)) 0.0))

;; doc 1 block rai thep -> (diem-chen key so-thanh ename phuong KHT) hoac nil
;; key = (n duong-kinh L2 mo1 mo2) da lam tron ; n = 2 (thang) 4 (2 mo) 5 (1 mo)
(defun tkq:read (e / ed o dy pk rot dir l1 l3 l4 l5 d1 d2 f1 f2 h1 h2 nh n ha hb l2 q nbase nb cnt dia sp)
  (setq ed (entget e))
  (if (and (= (cdr (assoc 0 ed)) "INSERT")
           (setq o (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
           (not (vl-catch-all-error-p o))
           (setq dy (tkq:dyn o))
           (assoc "L1" dy) (assoc "L3" dy) (assoc "D1" dy) (assoc "D2" dy)
           (setq pk (tkq:parse (tk:attval (tk:atts e) "DKT"))))
    (progn
      ;; gia tri tham so dong da la don vi ban ve (khong nhan ti le chen block)
      (setq l1 (tkq:g dy "L1") l3 (tkq:g dy "L3")
            l4 (tkq:g dy "L4") l5 (tkq:g dy "L5")
            d1 (tkq:g dy "D1") d2 (tkq:g dy "D2"))
      ;; L4/L5 = chieu dai mo: > 0 la co mo, = 0 la khong mo (khong dung co leg1/leg2)
      (setq f1 (> l4 0.5)
            f2 (> l5 0.5)
            h1 (if f1 l4 0.0) h2 (if f2 l5 0.0)
            nh (+ (if f1 1 0) (if f2 1 0))
            n  (cond ((= nh 0) 2) ((= nh 2) 4) (1 5))
            ha (if (= nh 1) (max h1 h2) h1)
            hb (if (= nh 1) 0.0 h2)
            l2 (+ l1 l3))
      (setq cnt (car pk) dia (cadr pk) sp (caddr pk))
      (setq q (/ (+ d1 d2) (/ (float sp) cnt)) nbase (fix (+ q 1e-6)))
      (setq nb (if (= *tkq-plus1* 1)
                 (1+ nbase)
                 (if (> (- q nbase) 1e-6) (1+ nbase) nbase)))
      (if (< nb 1) (setq nb 1))
      ;; huong thanh: block xoay 0/180 -> thanh nam theo X ; xoay 90/270 -> theo Y
      (setq rot (cond ((cdr (assoc 50 ed))) (1 0.0))
            dir (if (> (abs (sin rot)) 0.7071) "Y" "X"))
      (list (cdr (assoc 10 ed))
            (list n (float dia) (tkq:rd l2) (tkq:rd ha) (tkq:rd hb))
            (float nb)
            e
            dir
            (tk:attval (tk:atts e) "KHT"))
    )
  )
)

;; sap xep theo vi tri (thu tu danh so thanh)
(defun tkq:sort (lst)
  (vl-sort lst
    '(lambda (a b / pa pb cx cy)
       (setq pa (car a) pb (car b))
       (setq cx (if (= *tkq-xdir* 2) (> (car pa) (car pb)) (< (car pa) (car pb)))
             cy (if (= *tkq-ydir* 2) (< (cadr pa) (cadr pb)) (> (cadr pa) (cadr pb))))
       (if (= *tkq-ord* 1)
         (if (> (abs (- (car pa) (car pb))) *tkq-tol*) cx cy)
         (if (> (abs (- (cadr pa) (cadr pb))) *tkq-tol*) cy cx))))
)

;; gom theo key (rieng tung mat bang), giu thu tu xuat hien:
;; ((key tong-so-thanh (ename ...) phuong (KHT ...) mat-bang) ...)
;; phuong chi tach khi dat ten theo phuong ; b = (pt key nb ename dir KHT mat-bang)
(defun tkq:group (lst / g a b dd)
  (foreach b lst
    (setq dd (if (= *tkq-np* 1) (nth 4 b) nil))
    (setq a (vl-some '(lambda (x) (if (and (equal (car x) (cadr b)) (equal (cadddr x) dd)
                                           (equal (nth 5 x) (nth 6 b))) x)) g))
    (if a
      (setq g (subst (list (car a) (+ (cadr a) (caddr b)) (append (caddr a) (list (cadddr b))) dd
                           (append (nth 4 a) (list (nth 5 b))) (nth 5 a))
                     a g))
      (setq g (append g (list (list (cadr b) (caddr b) (list (cadddr b)) dd (list (nth 5 b)) (nth 6 b)))))
    )
  )
  g
)

;; ten theo cach dat: "1" "2".. hoac "X1" "Y1"..
(defun tkq:nmfmt (dd n)
  (strcat (if (= *tkq-np* 1) (if (equal dd "Y") *tkq-py* *tkq-px*) "") (itoa n))
)

;; sap thu tu va dat ten: ((ten nhom da-doi-ten) ...)
;; QUY TAC DAT TEN AP DUNG RIENG TUNG MAT BANG: mat bang 1 (X roi Y hoac Y roi X theo setup),
;; xong moi sang mat bang 2 ... ; bo dem so (cx, cy) chay TIEP, khong quay ve so bat dau.
;; Bo chon "danh lai": giu ten KHT neu chi 1 nhom dung ten do, nhom trung ten thi danh lai theo thu tu
(defun tkq:assign (g / ord cand keep used cx cy res nm grp khs a shared regs rg gr)
  (foreach grp g
    (if (not (member (nth 5 grp) regs)) (setq regs (append regs (list (nth 5 grp))))))
  (foreach rg regs
    (setq gr (vl-remove-if-not '(lambda (x) (equal (nth 5 x) rg)) g))
    (setq ord
      (append ord
        (if (= *tkq-np* 1)
          (if (= *tkq-dord* 1)
            (append (vl-remove-if-not '(lambda (x) (equal (cadddr x) "X")) gr)
                    (vl-remove-if-not '(lambda (x) (equal (cadddr x) "Y")) gr))
            (append (vl-remove-if-not '(lambda (x) (equal (cadddr x) "Y")) gr)
                    (vl-remove-if-not '(lambda (x) (equal (cadddr x) "X")) gr)))
          gr))))
  (if (/= *tkq-wr* 1)
    (progn
      (foreach grp ord
        (setq khs (nth 4 grp) nm (car khs))
        (if (and nm (/= nm "") (vl-every '(lambda (x) (equal x nm)) khs))
          (setq cand (cons nm cand))))
      (foreach grp ord
        (setq khs (nth 4 grp) nm (car khs))
        (if (and nm (/= nm "") (vl-every '(lambda (x) (equal x nm)) khs)
                 (= 1 (length (vl-remove-if-not '(lambda (x) (equal x nm)) cand))))
          (setq keep (cons (cons grp nm) keep))))))
  (setq used (mapcar 'cdr keep) cx *tkq-start* cy *tkq-start*
        shared (and (= *tkq-np* 1) (= *tkq-px* "") (= *tkq-py* "")))
  (foreach grp ord
    (if (setq a (assoc grp keep))
      (setq res (cons (list (cdr a) grp nil) res))
      (progn
        (setq nm nil)
        (while (null nm)
          (if (and (= *tkq-np* 1) (equal (cadddr grp) "Y") (not shared))
            (setq nm (tkq:nmfmt "Y" cy) cy (1+ cy))
            (setq nm (tkq:nmfmt "X" cx) cx (1+ cx)))
          (if (member nm used) (setq nm nil)))
        (setq used (cons nm used))
        (setq res (cons (list nm grp T) res)))))
  ;; nho so tiep theo: lan quet sau tu bat dau tu so cuoi + 1 (van sua duoc trong setup)
  (setq *tkq-start* (max cx cy))
  (reverse res)
)

;; quet 1 mat bang: ss = tap chon, reg = so thu tu mat bang (1 = lop duoi, 2 = lop tren ...)
;; tra ve danh sach da sap xep theo vi tri, moi phan tu them mat-bang o cuoi
(defun tkq:scan (ss reg / i n lst b bad c2 c4 c5)
  (setq i 0 n (sslength ss) bad 0 c2 0 c4 0 c5 0)
  (repeat n
    (if (setq b (tkq:read (ssname ss i)))
      (setq lst (cons (append b (list reg)) lst))
      (setq bad (1+ bad)))
    (setq i (1+ i))
  )
  (foreach b lst
    (cond ((= (car (cadr b)) 2) (setq c2 (1+ c2)))
          ((= (car (cadr b)) 4) (setq c4 (1+ c4)))
          (T (setq c5 (1+ c5)))))
  (princ (strcat "\nMat bang " (itoa reg) ": nhan dang duoc " (itoa (length lst)) " block thep (khong mo TK_2: " (itoa c2)
                 ", 2 mo TK_4: " (itoa c4) ", 1 mo TK_5: " (itoa c5)
                 "), bo qua " (itoa bad) " block khac."))
  (if lst (tkq:sort (reverse lst)))
)

;; ---------------------------------------------------------------------------
;; Tao block TK_n kem attribute bang entmake (khong dung lenh INSERT)
;; ---------------------------------------------------------------------------
(defun tkq:tr (p bp pt sc)
  (list (+ (car pt) (* sc (- (car p) (car bp))))
        (+ (cadr pt) (* sc (- (cadr p) (cadr bp))))
        0.0)
)

(defun tkq:mkins (nm pt sc vals / bd bp e ed ie lay hj vj tg)
  (setq bd (tblsearch "BLOCK" nm) bp (cdr (assoc 10 bd)) lay (tk:nz *tkq-layo* (tkq:layk)))
  (entmake (list '(0 . "INSERT") '(66 . 1) (cons 8 lay) (cons 2 nm) (cons 10 pt)
                 (cons 41 sc) (cons 42 sc) (cons 43 sc) '(50 . 0.0)))
  (setq e (cdr (assoc -2 bd)))
  (while e
    (setq ed (entget e))
    (if (= (cdr (assoc 0 ed)) "ATTDEF")
      (progn
        (setq hj (cond ((cdr (assoc 72 ed))) (1 0))
              vj (cond ((cdr (assoc 74 ed))) (1 0))
              tg (cdr (assoc 2 ed)))
        (entmake
          (append
            (list '(0 . "ATTRIB")
                  (cons 8 (tk:nz *tkq-txtlay* (cdr (assoc 8 ed))))
                  (cons 10 (tkq:tr (cdr (assoc 10 ed)) bp pt sc))
                  (cons 40 (* sc (cdr (assoc 40 ed))))
                  (cons 1 (tk:nz (cdr (assoc (strcase tg) vals))
                                 (if *tkq-defatt* (tk:nz (cdr (assoc 1 ed)) "") "")))
                  (cons 2 tg)
                  (cons 70 (logand 1 (cond ((cdr (assoc 70 ed))) (1 0))))
                  (cons 72 hj)
                  (cons 74 vj)
                  (cons 7 (tk:nz *tkq-txtsty* (cdr (assoc 7 ed))))
                  (cons 41 (cond ((cdr (assoc 41 ed))) (1 1.0)))
                  (cons 50 (cond ((cdr (assoc 50 ed))) (1 0.0))))
            (if (and (assoc 11 ed) (or (/= hj 0) (/= vj 0)))
              (list (cons 11 (tkq:tr (cdr (assoc 11 ed)) bp pt sc)))
              nil)))
      )
    )
    (setq e (entnext e))
  )
  (entmake '((0 . "SEQEND")))
  ;; INSERT chi duoc ghi vao ban ve sau SEQEND; entlast tra ve doi tuong chinh cuoi cung = block vua tao
  (setq ie (entlast))
  ie
)

;; ---------------------------------------------------------------------------
;; Ve bang thong ke (kich thuoc theo bang mau trong ban ve, ti le A3-50 = 1)
;;   cot (tuong doi goc block TK_1): -664 -11 438 2696 3147 4050 4728 5405 6308 7211
;;   hang cao 440, tieu de cao 903, chu cao 110
;; ---------------------------------------------------------------------------
(defun tkq:pt (o sc xr yr)
  (list (+ (car o) (* sc xr)) (+ (cadr o) (* sc yr)) 0.0)
)

(defun tkq:iota (n / r i)
  (setq i n)
  (repeat n (setq i (1- i) r (cons i r)))
  r
)

(defun tkq:mkln (a b lay)
  (entmake (list '(0 . "LINE") (cons 8 lay) (cons 10 a) (cons 11 b)))
)

(defun tkq:mktxr (p str h lay ang wf)
  (entmake (list '(0 . "TEXT") (cons 8 lay) (cons 10 p) (cons 11 p) (cons 40 h) (cons 1 str)
                 (cons 41 wf) (cons 7 (tk:nz *tkq-sty* (tk:nz (tkq:sty1 "sb") (getvar "TEXTSTYLE")))) '(72 . 1) '(73 . 2) (cons 50 ang)))
)

(defun tkq:mktx (p str h lay)
  (tkq:mktxr p str h lay 0.0 1.0)
)

;; nhieu dong chu nam ngang trong 1 o: tam cac dong cach nhau 2 x chieu cao chu,
;; ca cum can giua o (x, yc = tam o; h = chieu cao chu theo don vi A3-50; lines tu tren xuong)
(defun tkq:ml (o sc x yc lines h lay wf / n i)
  (setq n (length lines) i 0)
  (foreach s lines
    (tkq:mktxr (tkq:pt o sc x (+ yc (* (- (/ (1- n) 2.0) i) 2.0 h))) s (* sc h) lay 0.0 wf)
    (setq i (1+ i))
  )
)

;; rows = (((n dia l2 ha hb) sh sl1 sla) ...) ; p0 = goc tren-trai cua bang
;; segs = ((ten-cau-kien dong-SL so-dong) ...) lan luot theo cac hang cua bang ; giua cac doan co net ke dai
;; suot ca cot ten cau kien (nil = khong ghi ten cau kien, vd. bang goi trong)
(defun tkq:table (p0 rows sc segs / o lay layc lay2 m yb x y k r key n nm vals rp ie hh len wf xl bnd st sg yt yb2 span yc lines)
  (setq lay (tkq:lay) layc (tkq:layc) m (length rows)
        o (list (+ (car p0) (* sc 664.0)) (- (cadr p0) (* sc 1321.0)) 0.0)
        yb (- -21.0 (* 440.0 (1- m))))
  ;; ke ngang: vien + day tieu de (G-Thay), cac net giua cac hang (G-Others, khong ke qua cot ten c.kien)
  (setq lay2 (tkq:lay2))
  (foreach y (list 1321.0 418.0 yb)
    (tkq:mkln (tkq:pt o sc -664.0 y) (tkq:pt o sc 7211.0 y) lay))
  ;; vi tri (so hang, tinh tu 0) ket thuc moi doan cau kien (tru doan cuoi) = net ke dai suot bang
  (setq bnd nil st 0)
  (foreach sg segs
    (setq st (+ st (caddr sg)))
    (if (< st m) (setq bnd (cons (1- st) bnd))))
  (foreach k (tkq:iota (1- m))
    (if (member k bnd)
      (tkq:mkln (tkq:pt o sc -664.0 (- -21.0 (* 440.0 k))) (tkq:pt o sc 7211.0 (- -21.0 (* 440.0 k))) lay)
      (tkq:mkln (tkq:pt o sc -11.0 (- -21.0 (* 440.0 k))) (tkq:pt o sc 7211.0 (- -21.0 (* 440.0 k))) lay2)))
  (tkq:mkln (tkq:pt o sc 4050.0 858.0) (tkq:pt o sc 5405.0 858.0) lay)
  ;; ke dung
  (foreach x '(-664.0 -11.0 438.0 2696.0 3147.0 4050.0 4728.0 5405.0 6308.0 7211.0)
    (tkq:mkln (tkq:pt o sc x (if (= x 4728.0) 858.0 1321.0)) (tkq:pt o sc x yb) lay))
  ;; tieu de bang
  (tkq:mktx (tkq:pt o sc 3273.5 1511.0) *tkq-ten* (* sc 150.0) layc)
  ;; tieu de cot: chu cao 90, he so gian 0.85, cac dong trong cung 1 o cach nhau 2 x 90 (tam-tam),
  ;; ca cum can giua o (o tieu de cao 418..1321 tam 869.5 ; o SO LUONG 858..1321 tam 1089.5 ; o con 418..858 tam 638)
  (foreach r (list
               (list -337.5 869.5 (list "T\\U+00CAN" "C.KI\\U+1EC6N"))
               (list 213.5 869.5 (list "S\\U+1ED0" "T.T"))
               (list 1567.0 869.5 (list "H\\U+00CCNH D\\U+1EA0NG K\\U+00CDCH TH\\U+01AF\\U+1EDAC"))
               (list 2921.5 869.5 (list "%%c" "mm"))
               (list 3598.5 869.5 (list "CHI\\U+1EC0U D\\U+00C0I" "1 THANH" "mm"))
               (list 4727.5 1089.5 (list "S\\U+1ED0 L\\U+01AF\\U+1EE2NG"))
               (list 4389.0 638.0 (list "1 C.KI\\U+1EC6N"))
               (list 5066.5 638.0 (list "T.B\\U+1ED8"))
               (list 5856.5 869.5 (list "T\\U+1ED4NG CHI\\U+1EC0U" "D\\U+00C0I m"))
               (list 6759.5 869.5 (list "T\\U+1ED4NG T.L\\U+01AF\\U+1EE2NG" "kg")))
    (tkq:ml o sc (car r) (cadr r) (caddr r) 90.0 layc 0.85))
  ;; ten cau kien: chu dung, giua cot dau, moi doan (lan quet) 1 ten rieng, he so gian mac dinh 0.85
  ;; moi doan = (dong1 dong2): dong 1 ben trai, dong 2 (SL:..) ben phai, tam-tam cach nhau 2 x 110 ; thu chu neu cot qua ngan
  (setq hh (* sc 110.0) st 0)
  (foreach sg segs
    (setq yt (if (= st 0) 418.0 (- -21.0 (* 440.0 (1- st))))
          yb2 (- -21.0 (* 440.0 (1- (+ st (caddr sg)))))
          span (- yt yb2) yc (/ (+ yt yb2) 2.0)
          lines (vl-remove "" (list (car sg) (cadr sg))) k 0)
    (foreach r lines
      (setq len (* (strlen r) 80.0 sc)
            wf (max 0.5 (min 0.85 (/ (* 0.9 span sc) (max len 1.0))))
            xl (if (= (length lines) 1) 0.0 (if (= k 0) -110.0 110.0)))
      (tkq:mktxr (tkq:pt o sc (+ -337.5 xl) yc) r hh layc (/ pi 2.0) wf)
      (setq k (1+ k)))
    (setq st (+ st (caddr sg))))
  ;; cac hang du lieu
  (setq k 0)
  (foreach r (if *tkq-emp* nil rows)
    (setq key (car r) n (car key) nm (strcat "TK_" (itoa n))
          rp (tkq:pt o sc 0.0 (* -440.0 k))
          vals (list (cons "SH" (cadr r))
                     (cons "DK" (rtos (cadr key) 2 0))
                     (cons "L2" (rtos (caddr key) 2 0))
                     (cons "SL1" (rtos (caddr r) 2 0))
                     (cons "SLA" (rtos (cadddr r) 2 0))))
    (if (>= n 4) (setq vals (append vals (list (cons "L1" (rtos (nth 3 key) 2 0))))))
    (if (= n 4)  (setq vals (append vals (list (cons "L3" (rtos (nth 4 key) 2 0))))))
    (if (nth 5 r) (setq vals (append (nth 5 r) vals)))   ; TKQCK: gia tri them cho TK_6/7/8/9 (dong cu khong co phan tu 6)
    (setq ie (tkq:mkins nm rp (* sc *tkq-kbs*) vals))
    (tk:process ie nil)
    (setq k (1+ k))
  )
)

;; gan xdata TKQ_TBL = id cho cac doi tuong tao sau e0 (de lenh ghep khung nhan ra bang)
(defun tkq:tag (e0 id / e ty)
  (regapp *tkq-app*)
  (setq e (if e0 (entnext e0) (entnext)))
  (while e
    (setq ty (cdr (assoc 0 (entget e))))
    (if (member ty '("LINE" "TEXT" "INSERT"))
      (vl-catch-all-apply 'entmod
        (list (append (entget e) (list (list -3 (list *tkq-app* (cons 1000 id))))))))
    (setq e (entnext e))
  )
)

(defun tkq:setkht (e val / a)
  (if (setq a (assoc "KHT" (tk:atts e)))
    (progn (tk:setatt (cdr a) val) (entupd e)))
)

(defun tkq:desc (key)
  (strcat "TK_" (itoa (car key)) "  D" (rtos (cadr key) 2 0)
          "  L2=" (rtos (caddr key) 2 0)
          (if (> (nth 3 key) 0) (strcat "  mo1=" (rtos (nth 3 key) 2 0)) "")
          (if (> (nth 4 key) 0) (strcat "  mo2=" (rtos (nth 4 key) 2 0)) ""))
)

;; ---------------------------------------------------------------------------
;; Tu nap block TK_n tu Form_cad.dxf / Form_cad.dwg (cung thu muc voi file lisp)
;; khi ban ve chua co block. Thu muc duoc ghi nho trong registry (HKCU\Software\TKTHEP).
;; ---------------------------------------------------------------------------
(setq *tkq-dir* nil
      *tkq-fc-names* '("Form_cad.dxf" "Form_cad.dwg")
      *tkq-lsp-names* '("3. THANG -TKTHEP + QUET TK SAN.LSP" "TKTHEP + QUET TK SAN (THANG).LSP" "TKTHEP (THANG).LSP" "TKTHEP.LSP"))

(defun tkq:dnorm (d)
  (setq d (vl-string-translate "\\" "/" d))
  (if (and (> (strlen d) 0) (/= (substr d (strlen d)) "/")) (setq d (strcat d "/")))
  d
)

(defun tkq:reg-get ( / d)
  (setq d (vl-catch-all-apply 'vl-registry-read (list "HKEY_CURRENT_USER\\Software\\TKTHEP" "Dir")))
  (if (and (= (type d) 'STR) (/= d "")) d)
)

;; tim file Form_cad: thu muc file lisp -> thu muc da ghi nho -> thu muc ban ve -> support path
(defun tkq:fc-find ( / dirs d nm r f)
  (foreach nm *tkq-lsp-names*
    (if (and (null dirs) (setq f (findfile nm)))
      (setq dirs (list (vl-filename-directory f)))))
  (if *tkq-dir* (setq dirs (cons *tkq-dir* dirs)))
  (if (setq d (tkq:reg-get)) (setq dirs (append dirs (list d))))
  (setq dirs (append dirs (list (getvar "DWGPREFIX"))))
  (foreach d dirs
    (if (and (null r) d (/= d ""))
      (foreach nm *tkq-fc-names*
        (if (and (null r) (setq f (findfile (strcat (tkq:dnorm d) nm))))
          (setq r (vl-string-translate "\\" "/" f))))))
  (if (null r)
    (foreach nm *tkq-fc-names*
      (if (and (null r) (setq f (findfile nm)))
        (setq r (vl-string-translate "\\" "/" f)))))
  r
)

;; khong thay file -> hoi 1 lan va ghi nho thu muc
(defun tkq:fc-ask ( / f)
  (princ "\nKhong thay Form_cad.dxf/.dwg cung thu muc lisp. Chon file Form_cad (chi hoi 1 lan).")
  (setq f (getfiled "Chon file Form_cad.dxf hoac Form_cad.dwg" "" "dxf;dwg" 0))
  (if f
    (progn
      (setq *tkq-dir* (tkq:dnorm (vl-filename-directory f)))
      (vl-catch-all-apply 'vl-registry-write
        (list "HKEY_CURRENT_USER\\Software\\TKTHEP" "Dir" *tkq-dir*))
      (vl-string-translate "\\" "/" f)))
)

;; chen file vao ban ve roi xoa -> cac block long ben trong (TK_1...) o lai trong ban ve
(defun tkq:fc-import (f / b doc obj r n)
  (setq b (vl-filename-base f))
  (setq doc (vla-get-activedocument (vlax-get-acad-object)))
  (setq r (vl-catch-all-apply
            '(lambda ()
               (setq obj (vla-insertblock (vla-get-modelspace doc) (vlax-3d-point 0.0 0.0 0.0) f 1.0 1.0 1.0 0.0))
               (vla-delete obj))))
  (if (vl-catch-all-error-p r)
    (progn
      ;; du phong: lenh -INSERT
      (setvar "ATTREQ" 0)
      (vl-catch-all-apply '(lambda () (command "_.-insert" f (list 0.0 0.0 0.0) 1.0 1.0 0.0)))
      (setq n 0)
      (while (and (> (getvar "CMDACTIVE") 0) (< n 5)) (command "") (setq n (1+ n)))
      (if (and (entlast) (= (cdr (assoc 0 (entget (entlast)))) "INSERT")
               (= (strcase (cdr (assoc 2 (entget (entlast))))) (strcase b)))
        (entdel (entlast)))))
  (if (tblsearch "BLOCK" b)
    (vl-catch-all-apply '(lambda () (command "_.-purge" "_b" b "_n"))))
  (setq n 0)
  (while (and (> (getvar "CMDACTIVE") 0) (< n 5)) (command "") (setq n (1+ n)))
  (princ)
)

;; bao dam cac block trong danh sach co trong ban ve; thieu thi nap tu Form_cad. Tra ve T neu du.
(defun tkq:fc-ensure (names / miss f n)
  (foreach n names
    (if (and (not (tblsearch "BLOCK" n)) (not (member n miss))) (setq miss (cons n miss))))
  (if miss
    (progn
      (princ (strcat "\nBan ve chua co block: " (apply 'strcat (mapcar '(lambda (x) (strcat x " ")) miss))))
      (setq f (tkq:fc-find))
      (if (null f) (setq f (tkq:fc-ask)))
      (if f
        (progn (princ (strcat "\nDang nap block tu " f " ..."))
               (tkq:fc-import f)))
      (setq miss (vl-remove-if '(lambda (x) (tblsearch "BLOCK" x)) miss))
      (if miss
        (princ (strcat "\nVan thieu block: " (apply 'strcat (mapcar '(lambda (x) (strcat x " ")) miss))
                       "- kiem tra Form_cad.")))
    )
  )
  (null miss)
)

;; chia cac hang cua 1 bang thanh cac doan theo lan quet (mat bang): ((ten dong-SL so-hang) ...)
(defun tkq:segs (rows nms / runs reg cks)
  (if (and (= *tkq-one* 1) (> (length nms) 1))
    ;; chung 1 ten: 1 doan duy nhat cho ca bang (SL chi hien khi cac lan quet cung so luong)
    (progn
      (setq cks (mapcar 'cdr nms))
      (list (list (car (car nms))
                  (if (vl-every '(lambda (x) (= x (car cks))) cks)
                    (strcat "(SL:" (if (< (car cks) 10) "0" "") (rtos (car cks) 2 0) ")")
                    "")
                  (length rows))))
    (tkq:segs1 rows nms))
)

(defun tkq:segs1 (rows nms / runs reg)
  (foreach r rows
    (setq reg (nth 4 r))
    (if (and runs (= (car (car runs)) reg))
      (setq runs (cons (cons reg (1+ (cdr (car runs)))) (cdr runs)))
      (setq runs (cons (cons reg 1) runs))))
  (mapcar '(lambda (x)
             (list (car (nth (1- (car x)) nms))
                   (strcat "(SL:" (if (< (cdr (nth (1- (car x)) nms)) 10) "0" "")
                           (rtos (cdr (nth (1- (car x)) nms)) 2 0) ")")
                   (cdr x)))
          (reverse runs))
)

;; lst = ket qua tkq:scan (nhieu mat bang) ; p0 = goc tren-trai bang (WCS)
;; nms = ((ten . so-cau-kien) ...) theo thu tu lan quet (mat bang 1, 2, ...)
;; *tkq-sep* = 1 : moi lan quet 1 bang rieng ; 0 : chung 1 bang (het dong thi tu sang bang moi)
(defun tkq:build (lst p0 nms / g asg rows k r e sc ok maxr cur m p j id e0 sh grp reg nreg ck bt bts nm cks ckd rg rs rs0)
  (setq sc (/ *tkq-tl* 50.0) g (tkq:group lst) k 0)
  (setq ok (tkq:fc-ensure (mapcar '(lambda (x) (strcat "TK_" (itoa (car (car x))))) g)))
  (if (and ok g)
    (progn
      (setq asg (tkq:assign g))
      (princ "\n  MB  Ten    Thanh                                   SL/1CK")
      (foreach r asg
        (setq grp (cadr r) sh (car r) k (1+ k) reg (nth 5 grp)
              ck (float (cdr (nth (1- reg) nms))))
        (setq rows (append rows (list (list (car grp) sh (cadr grp) (* (cadr grp) ck) reg))))
        ;; ghi KHT vao block: tat ca (khi chon danh lai) hoac chi cac nhom bi doi ten
        (if (caddr r) (foreach e (caddr grp) (tkq:setkht e sh)))
        (princ (strcat "\n  " (itoa reg) "   " sh "    " (tkq:desc (car grp))
                       (if (cadddr grp) (strcat "  phuong " (cadddr grp)) "")
                       "    " (rtos (cadr grp) 2 0)
                       (if (caddr r) "" "   (giu ten cu)")))
      )
      ;; chia thanh cac "dot" (moi dot = cac dong cua 1 bang, tu sang bang moi khi qua so dong toi da)
      ;; tach rieng: moi lan quet 1 dot ; chung: tat ca 1 dot, cac lan quet cach nhau bang net ke dai + ten rieng
      (setq nreg (length nms))
      (if (and (= *tkq-sep* 1) (> nreg 1))
        (progn
          (setq rg 1)
          (repeat nreg
            (setq bts (append bts (list (vl-remove-if-not '(lambda (x) (= (nth 4 x) rg)) rows))))
            (setq rg (1+ rg))))
        (setq bts (list rows)))
      (setq maxr (if (and (= *tkq-split* 1) (> *tkq-maxr* 0)) *tkq-maxr* 1000000))
      (setq j 0)
      (foreach rs0 bts
        (setq rs rs0)
        (while rs
          (setq cur nil m 0)
          (while (and rs (< m maxr))
            (setq cur (cons (car rs) cur) rs (cdr rs) m (1+ m)))
          (setq cur (reverse cur))
          (setq p (list (+ (car p0) (* j 8650.0 sc)) (cadr p0) 0.0))
          (setq id (strcat "T" (rtos (getvar "DATE") 2 6) "_" (itoa j)))
          (setq e0 (entlast))
          (tkq:table p cur sc (tkq:segs cur nms))
          (tkq:tag e0 id)
          (setq j (1+ j))
        )
      )
      (princ (strcat "\nDa tao " (itoa j) " bang, " (itoa k) " dong, " (itoa nreg) " lan quet ("
                     (if (and (= *tkq-sep* 1) (> nreg 1)) "moi lan quet 1 bang" "chung bang") ")."))
      (if (> *tk-over* 0)
        (princ (strcat "\n** Co " (itoa *tk-over*)
                       " thanh dai hon 11.7m nhung chua dat chieu dai noi. Dung lenh CDNT.")))
      T
    )
  )
)

;; ---------------------------------------------------------------------------
;; Bang setup (DCL tu sinh) + du phong dong lenh
;; ---------------------------------------------------------------------------
(defun tkq:dcl-write (fn / f tabs)
  (setq tabs
    '("  : row {"
      "    : button { key = \"t1\"; label = \"Thi\\U+1EBFt l\\U+1EADp\"; fixed_width = true; width = 14; }"
      "    : button { key = \"t2\"; label = \"L\\U+1EC7nh t\\U+1EAFt\"; fixed_width = true; width = 14; }"
      "    : button { key = \"t3\"; label = \"H\\U+01B0\\U+1EDBng d\\U+1EABn\"; fixed_width = true; width = 14; }"
      "    : button { key = \"t4\"; label = \"Layer/Style\"; fixed_width = true; width = 14; }"
      "  }"))
  (if (setq f (tkq:fopen fn))
    (progn
      ;; ---- tab 1: thiet lap
      (tkq:wl "tkq_set : dialog {" f)
      (tkq:wl "  label = \"Th\\U+1ED1ng k\\U+00EA th\\U+00E9p s\\U+00E0n - Thi\\U+1EBFt l\\U+1EADp qu\\U+00E9t\";" f)
      (foreach l tabs (tkq:wl l f))
      (foreach l
        '("  : boxed_column {"
          "    label = \"Th\\U+00F4ng s\\U+1ED1\";"
          "    : edit_box { label = \"T\\U+1EC9 l\\U+1EC7 b\\U+1EA3n v\\U+1EBD (A3-50 -> 50)\"; key = \"tl\"; edit_width = 8; }"
          "    : edit_box { label = \"L\\U+00E0m tr\\U+00F2n chi\\U+1EC1u d\\U+00E0i (mm)\"; key = \"rnd\"; edit_width = 8; }"
          "    : edit_box { label = \"T\\U+1EC9 l\\U+1EC7 ch\\U+00E8n block TK_n trong b\\U+1EA3ng (1 = th\\U+01B0\\U+1EDDng ; 0.1 = nh\\U+1ECF 10 l\\U+1EA7n)\"; key = \"kbs\"; edit_width = 8; }"
          "    : toggle { label = \"S\\U+1ED1 thanh = D/a + 1 (c\\U+1ED9ng th\\U+00EAm 1 thanh \\U+0111\\U+1EA7u)\"; key = \"p1\"; }"
          "  }"
          "  : boxed_column {"
          "    label = \"\\U+0110\\U+1EB7t t\\U+00EAn thanh (\\U+00E1p d\\U+1EE5ng ri\\U+00EAng t\\U+1EEBng m\\U+1EB7t b\\U+1EB1ng, m\\U+1EB7t b\\U+1EB1ng sau \\U+0111\\U+00E1nh s\\U+1ED1 ti\\U+1EBFp)\";"
          "    : toggle { label = \"\\U+0110\\U+00E1nh l\\U+1EA1i s\\U+1ED1 hi\\U+1EC7u thanh (b\\U+1ECF ch\\U+1ECDn: ch\\U+1EC9 \\U+0111\\U+00E1nh l\\U+1EA1i thanh tr\\U+00F9ng t\\U+00EAn)\"; key = \"wr\"; }"
          "    : edit_box { label = \"S\\U+1ED1 th\\U+1EE9 t\\U+1EF1 b\\U+1EAFt \\U+0111\\U+1EA7u\"; key = \"st\"; edit_width = 8; }"
          "    : toggle { label = \"\\U+0110\\U+1EB7t t\\U+00EAn theo ph\\U+01B0\\U+01A1ng (c\\U+00F3 ti\\U+1EC1n t\\U+1ED1)\"; key = \"np\"; }"
          "    : row {"
          "      : edit_box { label = \"Ti\\U+1EC1n t\\U+1ED1 X (\\U+0111\\U+1EC3 tr\\U+1ED1ng = kh\\U+00F4ng c\\U+00F3)\"; key = \"px\"; edit_width = 5; }"
          "      : edit_box { label = \"Ti\\U+1EC1n t\\U+1ED1 Y\"; key = \"py\"; edit_width = 5; }"
          "    }"
          "    : radio_column {"
          "      : radio_button { label = \"\\U+0110\\U+00E1nh h\\U+1EBFt ph\\U+01B0\\U+01A1ng ngang (X) r\\U+1ED3i m\\U+1EDBi \\U+0111\\U+1EBFn ph\\U+01B0\\U+01A1ng d\\U+1ECDc (Y)\"; key = \"d1\"; }"
          "      : radio_button { label = \"\\U+0110\\U+00E1nh h\\U+1EBFt ph\\U+01B0\\U+01A1ng d\\U+1ECDc (Y) r\\U+1ED3i m\\U+1EDBi \\U+0111\\U+1EBFn ph\\U+01B0\\U+01A1ng ngang (X)\"; key = \"d2\"; }"
          "    }"
          "  }"
          "  : boxed_column {"
          "    label = \"Th\\U+1EE9 t\\U+1EF1 qu\\U+00E9t (ch\\U+1ECDn t\\U+00F9y \\U+00FD h\\U+01B0\\U+1EDBng ngang, h\\U+01B0\\U+1EDBng d\\U+1ECDc, \\U+01B0u ti\\U+00EAn)\";"
          "    : row {"
          "      : radio_column {"
          "        : radio_button { label = \"Tr\\U+00E1i -> Ph\\U+1EA3i\"; key = \"x1\"; }"
          "        : radio_button { label = \"Ph\\U+1EA3i -> Tr\\U+00E1i\"; key = \"x2\"; }"
          "      }"
          "      : radio_column {"
          "        : radio_button { label = \"Tr\\U+00EAn -> D\\U+01B0\\U+1EDBi\"; key = \"y1\"; }"
          "        : radio_button { label = \"D\\U+01B0\\U+1EDBi -> Tr\\U+00EAn\"; key = \"y2\"; }"
          "      }"
          "    }"
          "    : radio_column {"
          "      : radio_button { label = \"\\U+01AFu ti\\U+00EAn ph\\U+01B0\\U+01A1ng ngang (X): h\\U+1EBFt h\\U+00E0ng ngang tr\\U+01B0\\U+1EDBc, r\\U+1ED3i \\U+0111\\U+1EBFn d\\U+1ECDc\"; key = \"o1\"; }"
          "      : radio_button { label = \"\\U+01AFu ti\\U+00EAn ph\\U+01B0\\U+01A1ng d\\U+1ECDc (Y): h\\U+1EBFt h\\U+00E0ng d\\U+1ECDc tr\\U+01B0\\U+1EDBc, r\\U+1ED3i \\U+0111\\U+1EBFn ngang\"; key = \"o2\"; }"
          "    }"
          "  }"
          "  : boxed_column {"
          "    label = \"Th\\U+1EE9 t\\U+1EF1 gh\\U+00E9p khung (TKGHEPKHUNG) - x\\U+1EBFp c\\U+00E1c b\\U+1EA3ng v\\U+00E0o khung theo v\\U+1ECB tr\\U+00ED\";"
          "    : row {"
          "      : radio_row {"
          "        : radio_button { label = \"Tr\\U+00E1i -> Ph\\U+1EA3i\"; key = \"gx1\"; }"
          "        : radio_button { label = \"Ph\\U+1EA3i -> Tr\\U+00E1i\"; key = \"gx2\"; }"
          "      }"
          "      : radio_row {"
          "        : radio_button { label = \"Tr\\U+00EAn -> D\\U+01B0\\U+1EDBi\"; key = \"gy1\"; }"
          "        : radio_button { label = \"D\\U+01B0\\U+1EDBi -> Tr\\U+00EAn\"; key = \"gy2\"; }"
          "      }"
          "    }"
          "    : radio_column {"
          "      : radio_button { label = \"D\\U+1ECDc tr\\U+01B0\\U+1EDBc: h\\U+1EBFt c\\U+1ED9t (tr\\U+00EAn xu\\U+1ED1ng d\\U+01B0\\U+1EDBi) r\\U+1ED3i sang c\\U+1ED9t k\\U+1EBF b\\U+00EAn\"; key = \"go1\"; }"
          "      : radio_button { label = \"Ngang tr\\U+01B0\\U+1EDBc: h\\U+1EBFt h\\U+00E0ng (tr\\U+00E1i sang ph\\U+1EA3i) r\\U+1ED3i xu\\U+1ED1ng h\\U+00E0ng k\\U+1EBF\"; key = \"go2\"; }"
          "    }"
          "  }"
          "  : boxed_column {"
          "    label = \"T\\U+00E1ch b\\U+1EA3ng\";"
          "    : toggle { label = \"Qu\\U+00E9t nhi\\U+1EC1u l\\U+1EA7n: m\\U+1ED7i l\\U+1EA7n qu\\U+00E9t 1 b\\U+1EA3ng ri\\U+00EAng (b\\U+1ECF ch\\U+1ECDn = chung 1 b\\U+1EA3ng)\"; key = \"sep\"; }"
          "    : toggle { label = \"T\\U+1EF1 \\U+0111\\U+1ED9ng t\\U+00E1ch b\\U+1EA3ng (h\\U+1EBFt s\\U+1ED1 d\\U+00F2ng t\\U+1ED1i \\U+0111a th\\U+00EC sang b\\U+1EA3ng m\\U+1EDBi)\"; key = \"sp\"; }"
          "    : edit_box { label = \"S\\U+1ED1 d\\U+00F2ng t\\U+1ED1i \\U+0111a / 1 b\\U+1EA3ng\"; key = \"mr\"; edit_width = 8; }"
          "  }"
          "  : row {"
          "    : button { key = \"accept\"; label = \"Qu\\U+00E9t\"; is_default = true; fixed_width = true; width = 14; }"
          "    : button { key = \"cancel\"; label = \"H\\U+1EE7y b\\U+1ECF\"; is_cancel = true; fixed_width = true; width = 14; }"
          "  }"
          "  : text { key = \"error\"; width = 56; }"
          "}")
        (tkq:wl l f))
      ;; ---- tab 2 (lenh tat) va tab 3 (huong dan)
      (foreach l (tkq:cmd-dcl tabs) (tkq:wl l f))
      (foreach l (tkq:hlp-dcl tabs) (tkq:wl l f))
      ;; ---- tab 4 (trong setup) + lenh TKLAYER (khong tab) + hop thoai chon layer / style
      (foreach l (tkq:ls-dcl "tkq_ls" tabs) (tkq:wl l f))
      (foreach l (tkq:ls-dcl "tkq_ls2" nil) (tkq:wl l f))
      (foreach l
        '("tkq_pk : dialog {"
          "  label = \"Ch\\U+1ECDn layer / text style\";"
          "  : text { key = \"tt\"; width = 44; }"
          "  : list_box { key = \"lst\"; width = 44; height = 16; }"
          "  : row {"
          "    : button { key = \"pick\"; label = \"Pick tr\\U+00EAn b\\U+1EA3n v\\U+1EBD\"; fixed_width = true; width = 18; }"
          "    : button { key = \"vdef\"; label = \"V\\U+1EC1 m\\U+1EB7c \\U+0111\\U+1ECBnh\"; fixed_width = true; width = 16; }"
          "  }"
          "  : row {"
          "    : button { key = \"accept\"; label = \"OK\"; is_default = true; fixed_width = true; width = 12; }"
          "    : button { key = \"cancel\"; label = \"H\\U+1EE7y b\\U+1ECF\"; is_cancel = true; fixed_width = true; width = 12; }"
          "  }"
          "}")
        (tkq:wl l f))
      (close f)
      T
    )
  )
)





(defun tkq:dlg-init ()
  (set_tile "error" "")
  (set_tile "tl" (rtos *tkq-tl* 2 0))
  (set_tile "rnd" (rtos *tkq-rnd* 2 0))
  (set_tile "kbs" (rtos *tkq-kbs* 2 4))
  (set_tile "mr" (itoa *tkq-maxr*))
  (set_tile "p1" (itoa *tkq-plus1*))
  (set_tile "wr" (itoa *tkq-wr*))
  (set_tile "st" (itoa *tkq-start*))
  (set_tile "np" (itoa *tkq-np*))
  (set_tile "px" *tkq-px*)
  (set_tile "py" *tkq-py*)
  (set_tile "sp" (itoa *tkq-split*))
  (set_tile "sep" (itoa *tkq-sep*))
  (set_tile (if (= *tkq-ord* 1) "o1" "o2") "1")
  (set_tile (if (= *tkq-xdir* 1) "x1" "x2") "1")
  (set_tile (if (= *tkq-ydir* 1) "y1" "y2") "1")
  (set_tile (if (= *tkq-gord* 1) "go1" "go2") "1")
  (set_tile (if (= *tkq-gxdir* 1) "gx1" "gx2") "1")
  (set_tile (if (= *tkq-gydir* 1) "gy1" "gy2") "1")
  (set_tile (if (= *tkq-dord* 1) "d1" "d2") "1")
  (tkq:np-mode)
)

;; bat/tat cac o tien to va thu tu phuong theo o "Dat ten theo phuong"
(defun tkq:np-mode ( / k)
  (foreach k '("px" "py" "d1" "d2")
    (mode_tile k (if (= (get_tile "np") "1") 0 1)))
)

;; doc va kiem tra tab Thiet lap ; T = hop le (da luu vao bien chung)
(defun tkq:dlg-save ( / a b c d e bad)
  (tkq:st "error" "")
  (setq a (tk:num (get_tile "tl")) b (tk:num (get_tile "rnd")) c (tk:num (get_tile "mr"))
        d (tk:num (get_tile "st")) e (tk:num (get_tile "kbs")))
  (cond
    ((or (null e) (<= e 0)) (setq bad "T\\U+1EC9 l\\U+1EC7 ch\\U+00E8n block TK_n ph\\U+1EA3i > 0."))
    ((or (null a) (<= a 0)) (setq bad "T\\U+1EC9 l\\U+1EC7 ph\\U+1EA3i > 0."))
    ((or (null b) (< b 0)) (setq bad "Gi\\U+00E1 tr\\U+1ECB l\\U+00E0m tr\\U+00F2n ph\\U+1EA3i >= 0."))
    ((or (null c) (< c 1)) (setq bad "S\\U+1ED1 d\\U+00F2ng t\\U+1ED1i \\U+0111a ph\\U+1EA3i >= 1."))
    ((or (null d) (< d 0)) (setq bad "S\\U+1ED1 th\\U+1EE9 t\\U+1EF1 b\\U+1EAFt \\U+0111\\U+1EA7u ph\\U+1EA3i >= 0."))
    (T (setq *tkq-kbs* e *tkq-tl* a *tkq-rnd* b *tkq-maxr* (fix c) *tkq-start* (fix d)
             *tkq-ord* (if (= (get_tile "o1") "1") 1 2)
             *tkq-xdir* (if (= (get_tile "x1") "1") 1 2)
             *tkq-ydir* (if (= (get_tile "y1") "1") 1 2)
             *tkq-gord* (if (= (get_tile "go1") "1") 1 2)
             *tkq-gxdir* (if (= (get_tile "gx1") "1") 1 2)
             *tkq-gydir* (if (= (get_tile "gy1") "1") 1 2)
             *tkq-dord* (if (= (get_tile "d1") "1") 1 2)
             *tkq-split* (atoi (get_tile "sp"))
             *tkq-sep* (atoi (get_tile "sep"))
             *tkq-plus1* (atoi (get_tile "p1"))
             *tkq-wr* (atoi (get_tile "wr"))
             *tkq-np* (atoi (get_tile "np"))
             *tkq-px* (vl-string-trim " " (get_tile "px"))
             *tkq-py* (vl-string-trim " " (get_tile "py"))))
  )
  (if bad (progn (tkq:st "error" bad) nil) T)
)

(defun tkq:dlg-ok ()
  (if (tkq:dlg-save) (done_dialog 1))
)

;; chuyen tab: tab 1 phai luu truoc khi roi di
(defun tkq:dlg-tab (n)
  (if (or (/= *tkq-tab* 1) (tkq:dlg-save))
    (if (/= n *tkq-tab*) (done_dialog (+ 10 n))))
)



(defun tkq:yn (msg def / s)
  (initget "Co Khong")
  (setq s (getkword (strcat "\n" msg " [Co/Khong] <" (if (= def 1) "Co" "Khong") ">: ")))
  (cond ((null s) def) ((= s "Co") 1) (T 0))
)

(defun tkq:cmd-ui ( / s)
  (setq s (getreal (strcat "\nTi le ban ve <" (rtos *tkq-tl* 2 0) ">: ")))
  (if (and s (> s 0)) (setq *tkq-tl* s))
  (setq s (getreal (strcat "\nLam tron (mm) <" (rtos *tkq-rnd* 2 0) ">: ")))
  (if (and s (>= s 0)) (setq *tkq-rnd* s))
  (setq s (getreal (strcat "\nTi le chen block TK_n trong bang (1 = thuong) <" (rtos *tkq-kbs* 2 4) ">: ")))
  (if (and s (> s 0)) (setq *tkq-kbs* s))
  (setq *tkq-plus1* (tkq:yn "So thanh = D/a + 1" *tkq-plus1*))
  (setq *tkq-wr* (tkq:yn "Danh lai so hieu thanh (KHT)" *tkq-wr*))
  (setq *tkq-np* (tkq:yn "Dat ten theo phuong (X1.. Y1..)" *tkq-np*))
  (if (= *tkq-np* 1)
    (progn
      (setq s (getstring (strcat "\nTien to phuong X (- = khong co) <" *tkq-px* ">: ")))
      (if (/= s "") (setq *tkq-px* (if (= s "-") "" s)))
      (setq s (getstring (strcat "\nTien to phuong Y (- = khong co) <" *tkq-py* ">: ")))
      (if (/= s "") (setq *tkq-py* (if (= s "-") "" s)))
      (initget "1 2")
      (setq s (getkword (strcat "\nThu tu: 1 = ngang (X) roi doc (Y), 2 = doc roi ngang <" (itoa *tkq-dord*) ">: ")))
      (if s (setq *tkq-dord* (atoi s)))))
  (initget 4)
  (setq s (getint (strcat "\nSo thu tu bat dau <" (itoa *tkq-start*) ">: ")))
  (if s (setq *tkq-start* s))
  (initget "1 2")
  (setq s (getkword (strcat "\nHuong ngang: 1 = Trai->Phai, 2 = Phai->Trai <" (itoa *tkq-xdir*) ">: ")))
  (if s (setq *tkq-xdir* (atoi s)))
  (initget "1 2")
  (setq s (getkword (strcat "\nHuong doc: 1 = Tren->Duoi, 2 = Duoi->Tren <" (itoa *tkq-ydir*) ">: ")))
  (if s (setq *tkq-ydir* (atoi s)))
  (initget "1 2")
  (setq s (getkword (strcat "\nUu tien quet: 1 = phuong ngang truoc, 2 = phuong doc truoc <" (itoa *tkq-ord*) ">: ")))
  (if s (setq *tkq-ord* (atoi s)))
  ;; thu tu ghep khung
  (initget "1 2")
  (setq s (getkword (strcat "\nGhep khung - uu tien: 1 = tren xuong duoi truoc (het cot), 2 = trai sang phai truoc (het hang) <" (itoa *tkq-gord*) ">: ")))
  (if s (setq *tkq-gord* (atoi s)))
  (initget "1 2")
  (setq s (getkword (strcat "\nGhep khung - huong ngang: 1 = Trai->Phai, 2 = Phai->Trai <" (itoa *tkq-gxdir*) ">: ")))
  (if s (setq *tkq-gxdir* (atoi s)))
  (initget "1 2")
  (setq s (getkword (strcat "\nGhep khung - huong doc: 1 = Tren->Duoi, 2 = Duoi->Tren <" (itoa *tkq-gydir*) ">: ")))
  (if s (setq *tkq-gydir* (atoi s)))
  (setq *tkq-sep* (tkq:yn "Quet nhieu lan: moi lan quet 1 bang rieng (Khong = chung 1 bang)" *tkq-sep*))
  (setq *tkq-split* (tkq:yn "Tu dong tach bang" *tkq-split*))
  (if (= *tkq-split* 1)
    (progn
      (initget 6)
      (setq s (getint (strcat "\nSo dong toi da / bang <" (itoa *tkq-maxr*) ">: ")))
      (if s (setq *tkq-maxr* s))))
  T
)



;;; ===========================================================================
;;; LENH TKSANTHANG : setup -> quet chon block (tung mat bang) -> ten cau kien -> so cau kien -> pick diem dat bang
;;; ===========================================================================
;; ghi nho cai dat cho PHIEN LAM VIEC (vl-bb-set: dung chung giua cac ban ve dang mo,
;; mat khi tat CAD -> mo lai la mac dinh). Khong ghi registry.
(defun tkq:split (s / r k)
  (while (setq k (vl-string-search "|" s))
    (setq r (cons (substr s 1 k) r) s (substr s (+ k 2))))
  (reverse (cons s r))
)

(defun tkq:cfg-save ()
  (vl-catch-all-apply '(lambda ()
    (vl-bb-set 'TKQ_CFG
      (strcat (rtos *tkq-tl* 2 4) "|" (rtos *tkq-rnd* 2 4) "|" (itoa *tkq-ord*) "|" (itoa *tkq-split*) "|"
              (itoa *tkq-maxr*) "|" (itoa *tkq-plus1*) "|" (itoa *tkq-wr*) "|" (itoa *tkq-ck*) "|"
              (itoa *tkq-np*) "|" *tkq-px* "|" *tkq-py* "|" (itoa *tkq-dord*) "|" (itoa *tkq-start*) "|" *tkq-cname* "|" (itoa *tkq-xdir*) "|" (itoa *tkq-ydir*) "|" (rtos *tkq-kbs* 2 4)
              "|" (itoa *tkq-gord*) "|" (itoa *tkq-gxdir*) "|" (itoa *tkq-gydir*) "|" (itoa *tkq-sep*))))))

(defun tkq:cfg-load ( / v l)
  (vl-catch-all-apply '(lambda ()
    (if (and (setq v (vl-bb-ref 'TKQ_CFG))
             (= (type v) 'STR)
             (>= (length (setq l (tkq:split v))) 14))
      (progn
      (setq *tkq-tl* (atof (nth 0 l)) *tkq-rnd* (atof (nth 1 l)) *tkq-ord* (atoi (nth 2 l))
            *tkq-split* (atoi (nth 3 l)) *tkq-maxr* (atoi (nth 4 l)) *tkq-plus1* (atoi (nth 5 l))
            *tkq-wr* (atoi (nth 6 l)) *tkq-ck* (atoi (nth 7 l)) *tkq-np* (atoi (nth 8 l))
            *tkq-px* (nth 9 l) *tkq-py* (nth 10 l) *tkq-dord* (atoi (nth 11 l))
            *tkq-start* (atoi (nth 12 l)) *tkq-cname* (nth 13 l))
      (if (>= (length l) 16)
        (setq *tkq-xdir* (atoi (nth 14 l)) *tkq-ydir* (atoi (nth 15 l))))
      (if (and (>= (length l) 17) (> (atof (nth 16 l)) 0.0))
        (setq *tkq-kbs* (atof (nth 16 l))))
      (if (>= (length l) 20)
        (setq *tkq-gord* (if (= (atoi (nth 17 l)) 2) 2 1)
              *tkq-gxdir* (if (= (atoi (nth 18 l)) 2) 2 1)
              *tkq-gydir* (if (= (atoi (nth 19 l)) 2) 2 1)))
      (if (>= (length l) 21)
        (setq *tkq-sep* (if (= (atoi (nth 20 l)) 0) 0 1))))))))

(tkq:cfg-load)

;;; ---------------------------------------------------------------------------
;;; BANG CHON LAYER / TEXT STYLE (tab Layer/Style trong setup, hoac lenh TKLAYER)
;;; ---------------------------------------------------------------------------
(defun tkq:ls-save ( / s it)
  (setq s "V1")
  (foreach it *tkq-ls-items* (setq s (strcat s "|" (tkq:ls (car it)))))
  (vl-catch-all-apply '(lambda () (vl-bb-set 'TKQ_LS s)))
)

(defun tkq:ls-load ( / v l i)
  (vl-catch-all-apply '(lambda ()
    (if (and (setq v (vl-bb-ref 'TKQ_LS)) (= (type v) 'STR))
      (progn
        (setq l (tkq:split v))
        ;; ban cu (chua tach chu bang): 7 muc -> chu bang lay theo vien bang
        (if (= (length l) 8) (setq l (append (list (car l) (nth 1 l) (nth 1 l)) (cdr (cdr l)))))
        (if (and (>= (length l) 9) (<= (length l) (1+ (length *tkq-ls-items*))))
          (progn
            (setq i 1)
            (foreach it *tkq-ls-items*
              (if (nth i l) (tkq:ls-set (car it) (nth i l)))
              (setq i (1+ i)))))))))
)

(tkq:ls-load)

;; dong DCL cho cac hang (nhan + o go ten + nut Chon) theo loai L / S
(defun tkq:ls-dcl-rows (kind / r it)
  (foreach it *tkq-ls-items*
    (if (= (cadr it) kind)
      (setq r (append r (list
        (strcat "    : row { : text { label = \"" (caddr it) "\"; width = 36; }"
                " : edit_box { key = \"e_" (car it) "\"; edit_width = 20; }"
                " : button { key = \"c_" (car it) "\"; label = \"Ch\\U+1ECDn\"; fixed_width = true; width = 8; } }")))))
  )
  r
)

(defun tkq:ls-dcl (nm tabs / r)
  (setq r (list (strcat nm " : dialog {") "  label = \"TKTHEP - Layer / Text style\";"))
  (if tabs (setq r (append r tabs)))
  (append r
    (list "  : text { label = \"G\\U+00F5 t\\U+00EAn layer / text style ho\\U+1EB7c b\\U+1EA5m Ch\\U+1ECDn (danh s\\U+00E1ch / pick tr\\U+00EAn b\\U+1EA3n v\\U+1EBD)\"; }"
          "  : boxed_column {" "    label = \"Layer\";")
    (tkq:ls-dcl-rows "L")
    (list "  }" "  : boxed_column {" "    label = \"Text style (\\U+0111\\U+1EC3 tr\\U+1ED1ng = hi\\U+1EC7n h\\U+00E0nh / theo block)\";")
    (tkq:ls-dcl-rows "S")
    (list "  }"
          "  : row {"
          "    : button { key = \"def\"; label = \"M\\U+1EB7c \\U+0111\\U+1ECBnh\"; fixed_width = true; width = 14; }"
          "    : button { key = \"accept\"; label = \"OK\"; is_default = true; fixed_width = true; width = 12; }"
          "    : button { key = \"cancel\"; label = \"H\\U+1EE7y b\\U+1ECF\"; is_cancel = true; fixed_width = true; width = 12; }"
          "  }"
          "  : text { key = \"error\"; width = 70; }"
          "}"))
)

(defun tkq:ls-fill ( / it)
  (foreach it *tkq-ls-items* (set_tile (strcat "e_" (car it)) (tkq:ls (car it))))
)

(defun tkq:ls-read ( / it)
  (foreach it *tkq-ls-items*
    (tkq:ls-set (car it) (vl-string-trim " " (get_tile (strcat "e_" (car it))))))
)

(defun tkq:ls-valid ( / it v bad)
  (tkq:ls-read)
  (foreach it *tkq-ls-items*
    (setq v (tkq:ls (car it)))
    (cond
      (bad nil)
      ((and (= (cadr it) "L") (= v ""))
       (setq bad (strcat "Layer kh\\U+00F4ng \\U+0111\\U+01B0\\U+1EE3c \\U+0111\\U+1EC3 tr\\U+1ED1ng: " (caddr it))))
      ((vl-some '(lambda (c) (vl-string-search c v))
                '("|" "<" ">" "/" "\\" "\"" ":" ";" "?" "*" "," "=" "`"))
       (setq bad (strcat "T\\U+00EAn c\\U+00F3 k\\U+00FD t\\U+1EF1 kh\\U+00F4ng h\\U+1EE3p l\\U+1EC7: " (caddr it))))
      ((and (= (cadr it) "S") (/= v "") (null (tblsearch "STYLE" v)))
       (setq bad (strcat "Text style kh\\U+00F4ng t\\U+1ED3n t\\U+1EA1i: " v)))))
  (if bad
    (progn (tkq:st "error" bad) nil)
    (progn (tkq:ls-save) T))
)

(defun tkq:ls-ok ()
  (if (tkq:ls-valid) (done_dialog (if *tkq-ls-tab* 11 1)))
)

(defun tkq:ls-cancel ()
  (setq *tkq-ls* *tkq-ls-bak*)
  (done_dialog (if *tkq-ls-tab* 11 0))
)

(defun tkq:ls-tab (n)
  (if (tkq:ls-valid) (done_dialog (+ 10 n)))
)

(defun tkq:ls-chon (key)
  (tkq:ls-read)
  (setq *tkq-ls-cur* key)
  (done_dialog 100)
)

(defun tkq:ls-defall ( / it)
  (foreach it *tkq-ls-items* (tkq:ls-set (car it) (cadddr it)))
  (tkq:ls-fill)
  (set_tile "error" "")
)

;; danh sach ten layer / text style trong ban ve (sap A-Z)
(defun tkq:ls-names (kind / r d tb)
  (setq tb (if (= kind "L") "LAYER" "STYLE"))
  (setq d (tblnext tb T))
  (while d
    (if (and (/= (cdr (assoc 2 d)) "")
             (= 0 (logand 1 (cond ((cdr (assoc 70 d))) (1 0)))))
      (setq r (cons (cdr (assoc 2 d)) r)))
    (setq d (tblnext tb)))
  (vl-sort r '(lambda (a b) (< (strcase a) (strcase b))))
)

;; pick tren ban ve: layer cua doi tuong, hoac text style cua text / thuoc tinh
(defun tkq:ls-pick (kind / s ed)
  (if (= kind "L")
    (progn
      (setq s (entsel "\nPick doi tuong de lay layer: "))
      (if s (cdr (assoc 8 (entget (car s))))))
    (progn
      (setq s (nentsel "\nPick text de lay text style: "))
      (if s
        (progn
          (setq ed (entget (car s)))
          (if (assoc 7 ed)
            (cdr (assoc 7 ed))
            (progn (princ "\nDoi tuong khong co text style.") nil))))))
)

;; hop thoai danh sach de chon 1 muc
(defun tkq:ls-picker (id key / it kind names cur idx i n st nm)
  (setq it (assoc key *tkq-ls-items*) kind (cadr it)
        names (tkq:ls-names kind) cur (strcase (tkq:ls key)) i 0)
  (foreach n names
    (if (and (null idx) (= (strcase n) cur)) (setq idx i))
    (setq i (1+ i)))
  (setq st 2)
  (while (= st 2)
    (if (new_dialog "tkq_pk" id)
      (progn
        (tkq:st "tt" (strcat "Th\\U+00E0nh ph\\U+1EA7n: " (caddr it)))
        (start_list "lst")
        (foreach n names (add_list n))
        (end_list)
        (if idx (set_tile "lst" (itoa idx)))
        (setq *tkq-pk-i* idx)
        (action_tile "lst" "(progn (setq *tkq-pk-i* (atoi $value)) (if (= $reason 4) (done_dialog 1)))")
        (action_tile "pick" "(done_dialog 2)")
        (action_tile "vdef" "(done_dialog 3)")
        (action_tile "accept" "(done_dialog 1)")
        (action_tile "cancel" "(done_dialog 0)")
        (setq st (start_dialog))
        (cond
          ((= st 1)
           (if (and *tkq-pk-i* (< *tkq-pk-i* (length names)))
             (tkq:ls-set key (nth *tkq-pk-i* names))))
          ((= st 3) (tkq:ls-set key (tkq:ls-def key)))
          ((= st 2)
           (setq nm (tkq:ls-pick kind))
           (if nm (progn (tkq:ls-set key nm) (setq st 0))))))
      (setq st 0)))
)

;; vong lap hop thoai Layer/Style ; tra ve ma dong (1 OK, 0 huy ; 10+n khi doi tab)
(defun tkq:ls-loop (id dn / st it)
  (setq st 100)
  (while (= st 100)
    (if (new_dialog dn id)
      (progn
        (set_tile "error" "")
        (tkq:ls-fill)
        (foreach it *tkq-ls-items*
          (action_tile (strcat "c_" (car it)) (strcat "(tkq:ls-chon \"" (car it) "\")")))
        (action_tile "def" "(tkq:ls-defall)")
        (action_tile "accept" "(tkq:ls-ok)")
        (action_tile "cancel" "(tkq:ls-cancel)")
        (if *tkq-ls-tab*
          (progn
            (set_tile "t4" "[ Layer/Style ]")
            (action_tile "t1" "(tkq:ls-tab 1)")
            (action_tile "t2" "(tkq:ls-tab 2)")
            (action_tile "t3" "(tkq:ls-tab 3)")
            (action_tile "t4" "(tkq:ls-tab 4)")))
        (setq st (start_dialog))
        (if (= st 100) (tkq:ls-picker id *tkq-ls-cur*)))
      (setq st 0)))
  st
)

;; tab 4 trong hop thoai setup
(defun tkq:ls-tabrun (id)
  (setq *tkq-ls-tab* T *tkq-ls-bak* *tkq-ls*)
  (tkq:ls-loop id "tkq_ls")
)

;; lenh rieng: TKLAYER (TKLS)
(defun c:TKLAYER ( / fn id)
  (setq *tk-old-err* *error* *error* tk:err)
  (setq fn (strcat (getvar "TEMPPREFIX") (if (wcmatch (getvar "TEMPPREFIX") "*[/\\]") "" "\\") "tkq_ls.dcl"))
  (if (and (tkq:dcl-write fn) (> (setq id (load_dialog fn)) 0))
    (progn
      (setq *tkq-ls-tab* nil *tkq-ls-bak* *tkq-ls*)
      (tkq:ls-loop id "tkq_ls2")
      (unload_dialog id))
    (princ "\nKhong mo duoc hop thoai Layer / Text style."))
  (vl-file-delete fn)
  (setq *error* *tk-old-err*)
  (princ)
)



;; chon lan luot tung mat bang: mat bang 1 = lop duoi (ban ve tren), mat bang 2 = lop tren ...
;; Enter ngay o lan dau = quet tat ca ban ve hien tai nhu 1 mat bang. Tra ve danh sach gop
(defun tkq:pick-regions ( / ss lst reg done pr)
  (setq reg 0 done nil)
  (while (not done)
    (setq pr (cond
               ((= reg 0) "\nChon block thep MAT BANG 1 (lop DUOI = ban ve tren). Enter = quet tat ca (1 mat bang): ")
               ((= reg 1) "\nChon block thep MAT BANG 2 (lop TREN = ban ve duoi). Enter = ket thuc: ")
               (T (strcat "\nChon block thep MAT BANG " (itoa (1+ reg)) ". Enter = ket thuc: "))))
    (princ pr)
    (setq ss (ssget '((0 . "INSERT"))))
    (cond
      (ss
       (setq reg (1+ reg))
       (setq lst (append lst (tkq:scan ss reg))))
      ((= reg 0)
       (setq ss (ssget "_X" (list '(0 . "INSERT") (cons 410 (getvar "CTAB")))))
       (if ss (setq reg 1 lst (tkq:scan ss 1)))
       (setq done T))
      (T (setq done T)))
  )
  lst
)

(defun tkq:chk-vars ()
  (if (/= (type *tkq-cname*) 'STR) (setq *tkq-cname* "SAN"))
  (if (/= (type *tkq-ck*) 'INT) (setq *tkq-ck* 1))
  (if (/= (type *tkq-one*) 'INT) (setq *tkq-one* 0))
)

(defun tkq:dcl-nm (fn n / f i)
  (if (setq f (tkq:fopen fn))
    (progn
      (tkq:wl "tkq_nm : dialog {" f)
      (tkq:wl "  label = \"T\\U+00EAn c\\U+1EA5u ki\\U+1EC7n theo t\\U+1EEBng l\\U+1EA7n qu\\U+00E9t\";" f)
      (tkq:wl "  : text { label = \"Theo th\\U+1EE9 t\\U+1EF1 qu\\U+00E9t (l\\U+1EA7n 1 = m\\U+1EB7t b\\U+1EB1ng 1, ...). SL = s\\U+1ED1 l\\U+01B0\\U+1EE3ng c\\U+1EA5u ki\\U+1EC7n.\"; }" f)
      (tkq:wl "  : toggle { label = \"Chung 1 t\\U+00EAn cho t\\U+1EA5t c\\U+1EA3 l\\U+1EA7n qu\\U+00E9t (ch\\U+1EC9 ghi 1 t\\U+00EAn chung, vd. S\\U+00C0N T\\U+1EA6NG 1)\"; key = \"one\"; }" f)
      (setq i 1)
      (repeat n
        (tkq:wl (strcat "  : row { : text { label = \"L\\U+1EA7n qu\\U+00E9t " (itoa i) "\"; width = 14; }"
                            " : edit_box { key = \"n" (itoa i) "\"; edit_width = 26; }"
                            " : edit_box { label = \"SL\"; key = \"c" (itoa i) "\"; edit_width = 5; } }") f)
        (setq i (1+ i)))
      (foreach l
        '("  : row {"
          "    : button { key = \"accept\"; label = \"OK\"; is_default = true; fixed_width = true; width = 14; }"
          "    : button { key = \"cancel\"; label = \"H\\U+1EE7y b\\U+1ECF\"; is_cancel = true; fixed_width = true; width = 14; }"
          "  }"
          "  : text { key = \"error\"; width = 60; }"
          "}")
        (tkq:wl l f))
      (close f)
      T
    )
  )
)

;; bat/tat cac o ten tu lan 2 tro di theo o "Chung 1 ten"
(defun tkq:nm-one ( / i)
  (setq i 2)
  (while (<= i *tkq-nm-n*)
    (mode_tile (strcat "n" (itoa i)) (if (= (get_tile "one") "1") 1 0))
    (setq i (1+ i)))
)

(defun tkq:nm-accept ( / i nm x bad res one first)
  (tkq:st "error" "")
  (setq one (= (get_tile "one") "1") i 1)
  (while (and (<= i *tkq-nm-n*) (null bad))
    (setq nm (vl-string-trim " " (get_tile (strcat "n" (itoa i))))
          x (tk:num (get_tile (strcat "c" (itoa i)))))
    (if (= i 1) (setq first nm))
    (if (and one (> i 1)) (setq nm first))
    (cond
      ((= nm "") (setq bad (strcat "L\\U+1EA7n qu\\U+00E9t " (itoa i) ": t\\U+00EAn kh\\U+00F4ng \\U+0111\\U+01B0\\U+1EE3c \\U+0111\\U+1EC3 tr\\U+1ED1ng.")))
      ((or (null x) (< x 1)) (setq bad (strcat "L\\U+1EA7n qu\\U+00E9t " (itoa i) ": s\\U+1ED1 l\\U+01B0\\U+1EE3ng ph\\U+1EA3i >= 1.")))
      (T (setq res (append res (list (cons nm (fix (+ x 0.5))))))))
    (setq i (1+ i)))
  (if bad
    (tkq:st "error" bad)
    (progn (setq *tkq-nm-res* res *tkq-one* (if one 1 0)) (done_dialog 1)))
)

;; hoi ten + so luong cau kien cho tung lan quet: ((ten . SL) ...) hoac nil neu huy
(defun tkq:names-ui (n / fn id st i s x res)
  (tkq:chk-vars)
  (setq *tk-step* "ghi hop thoai ten cau kien")
  (setq *tkq-nm-n* n *tkq-nm-res* nil st 0)
  (setq fn (strcat (getvar "TEMPPREFIX") (if (wcmatch (getvar "TEMPPREFIX") "*[/\\]") "" "\\") "tkq_nm.dcl"))
  (if (and (tkq:dcl-nm fn n) (> (setq id (load_dialog fn)) 0) (new_dialog "tkq_nm" id))
    (progn
      (setq *tk-step* "nap du lieu hop thoai ten cau kien")
      (set_tile "error" "")
      (setq i 1)
      (repeat n
        (set_tile (strcat "n" (itoa i)) (if (= *tkq-one* 1) *tkq-cname* (strcat *tkq-cname* " " (itoa i))))
        (set_tile (strcat "c" (itoa i)) (itoa *tkq-ck*))
        (setq i (1+ i)))
      (set_tile "one" (itoa *tkq-one*))
      (tkq:nm-one)
      (action_tile "one" "(tkq:nm-one)")
      (action_tile "accept" "(tkq:nm-accept)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq st (start_dialog))
      (unload_dialog id)
      (vl-file-delete fn)
      (if (= st 1) *tkq-nm-res*))
    (progn
      (if fn (vl-file-delete fn))
      (princ "\nKhong mo duoc hop thoai, nhap ten tung lan quet tren dong lenh.")
      (setq *tkq-one* (tkq:yn "Chung 1 ten cho tat ca lan quet" *tkq-one*))
      (setq i 1)
      (repeat n
        (if (and (= *tkq-one* 1) (> i 1))
          (setq s (car (car res)))
          (progn
            (setq s (getstring T (strcat "\nLan quet " (itoa i) " - ten cau kien <" *tkq-cname* (if (= *tkq-one* 1) "" (strcat " " (itoa i))) ">: ")))
            (if (= s "") (setq s (if (= *tkq-one* 1) *tkq-cname* (strcat *tkq-cname* " " (itoa i)))))))
        (initget 6)
        (setq x (getint (strcat "\nLan quet " (itoa i) " - so luong cau kien <" (itoa *tkq-ck*) ">: ")))
        (setq res (append res (list (cons s (if x x *tkq-ck*)))))
        (setq i (1+ i)))
      res)
  )
)

(defun c:TKSANTHANG ( / lst ck p0 cn nreg nms)
  (setq *tk-old-err* *error* *error* tk:err)
  (setq *tk-over* 0 *tk-step* "thiet lap")
  (if (tkq:setup)
    (progn
      (tkq:cfg-save)
      (setq *tk-step* "quet block")
      (setq lst (tkq:pick-regions))
      (if lst
        (progn
          (setq nreg (apply 'max (mapcar '(lambda (b) (nth 6 b)) lst)))
          ;; thu tu: quet -> ten cau kien -> so cau kien -> pick diem dat bang
          (setq *tk-step* "nhap ten cau kien")
          (tkq:chk-vars)
          (if (> nreg 1)
            ;; nhieu lan quet: 1 danh sach ten + SL cho tung lan quet
            (setq nms (tkq:names-ui nreg))
            (progn
              (setq cn (getstring T (strcat "\nTen cau kien <" *tkq-cname* ">: ")))
              (if (and cn (/= cn "")) (setq *tkq-cname* cn))
              (initget 6)
              (setq ck (getint (strcat "\nSo luong cau kien <" (itoa *tkq-ck*) ">: ")))
              (if ck (setq *tkq-ck* ck) (setq ck *tkq-ck*))
              (setq nms (list (cons *tkq-cname* ck)))))
          (if nms
            (progn
              (setq *tkq-ck* (cdr (car nms)))
              (initget 1)
              (setq p0 (getpoint "\nDiem dat bang thong ke (goc tren-trai): "))
              (if p0
                (progn
                  (tkq:cfg-save)
                  (setq *tk-step* "tao bang")
                  (tkq:build lst (trans p0 1 0) nms)
                  (setq *tk-step* nil)
                  (tkq:cfg-save)
                )
              )
            )
            (princ "\nDa huy.")
          )
        )
        (princ "\nKhong tim thay block thep nao (can block dong co L1 L3 D1 D2 va thuoc tinh DKT).")
      )
    )
  )
  (setq *error* *tk-old-err*)
  (princ)
)

(defun c:TKTHEP_QUET () (c:TKSANTHANG))


;;; ===========================================================================
;;; GBTKTHANG : goi bang thong ke trong (ten bang, ti le, so dong)
;;; GTTTHANG  : goi thanh thep (block TK_n) - diem pick = goc tren cung (dau x) cua o
;;; TKDYN     : xem thuoc tinh dong cua 1 block rai thep (chan doan nhan dang mo)
;;; ===========================================================================
(defun tkq:dcl-gb (fn / f)
  (if (setq f (tkq:fopen fn))
    (progn
      (foreach l
        '("gb_set : dialog {"
          "  label = \"G\\U+1ECDi b\\U+1EA3ng th\\U+1ED1ng k\\U+00EA\";"
          "  : edit_box { label = \"T\\U+00EAn b\\U+1EA3ng (\\U+0111\\U+1EC3 tr\\U+1ED1ng = B\\U+1EA2NG TH\\U+1ED0NG K\\U+00CA)\"; key = \"ten\"; edit_width = 30; }"
          "  : edit_box { label = \"T\\U+1EC9 l\\U+1EC7 (A3-50 -> 50)\"; key = \"tl\"; edit_width = 8; }"
          "  : edit_box { label = \"S\\U+1ED1 d\\U+00F2ng\"; key = \"mr\"; edit_width = 8; }"
          "  : row {"
          "    : button { key = \"accept\"; label = \"G\\U+1ECDi\"; is_default = true; fixed_width = true; width = 14; }"
          "    : button { key = \"cancel\"; label = \"H\\U+1EE7y b\\U+1ECF\"; is_cancel = true; fixed_width = true; width = 14; }"
          "  }"
          "  : text { key = \"error\"; width = 44; }"
          "}"
          "gtt_set : dialog {"
          "  label = \"G\\U+1ECDi thanh th\\U+00E9p\";"
          "  : popup_list { label = \"Lo\\U+1EA1i thanh\"; key = \"typ\"; edit_width = 30; }"
          "  : edit_box { label = \"T\\U+1EC9 l\\U+1EC7 (A3-50 -> 50)\"; key = \"tl\"; edit_width = 8; }"
          "  : row {"
          "    : button { key = \"accept\"; label = \"G\\U+1ECDi\"; is_default = true; fixed_width = true; width = 14; }"
          "    : button { key = \"cancel\"; label = \"H\\U+1EE7y b\\U+1ECF\"; is_cancel = true; fixed_width = true; width = 14; }"
          "  }"
          "  : text { key = \"error\"; width = 44; }"
          "}")
        (tkq:wl l f))
      (close f)
      T
    )
  )
)

;; chay 1 hop thoai: tra ve 1 = OK, 0 = huy, nil = khong mo duoc hop thoai
(defun tkq:dlg2 (dn init acc / fn id st)
  (setq fn (strcat (getvar "TEMPPREFIX") (if (wcmatch (getvar "TEMPPREFIX") "*[/\\]") "" "\\") "tkq_gb.dcl"))
  (if (and (tkq:dcl-gb fn) (> (setq id (load_dialog fn)) 0))
    (progn
      (if (new_dialog dn id)
        (progn
          (apply init nil)
          (action_tile "accept" acc)
          (action_tile "cancel" "(done_dialog 0)")
          (setq st (start_dialog))))
      (unload_dialog id)))
  (vl-file-delete fn)
  st
)

(defun tkq:gb-init ()
  (set_tile "error" "")
  (set_tile "ten" *tkq-gb-ten*)
  (set_tile "tl" (rtos *tkq-gb-tl* 2 0))
  (set_tile "mr" (itoa *tkq-gb-rows*))
)

(defun tkq:gb-ok ( / a c)
  (setq a (tk:num (get_tile "tl")) c (tk:num (get_tile "mr")))
  (cond
    ((or (null a) (<= a 0)) (tkq:st "error" "T\\U+1EC9 l\\U+1EC7 ph\\U+1EA3i > 0."))
    ((or (null c) (< c 1)) (tkq:st "error" "S\\U+1ED1 d\\U+00F2ng ph\\U+1EA3i >= 1."))
    (T (setq *tkq-gb-tl* a *tkq-gb-rows* (fix c)
             *tkq-gb-ten* (vl-string-trim " " (get_tile "ten")))
       (done_dialog 1)))
)

(defun tkq:gb-cmd ( / s)
  (setq s (getstring T (strcat "\nTen bang <" (if (= *tkq-gb-ten* "") "BANG THONG KE" *tkq-gb-ten*) ">: ")))
  (if (/= s "") (setq *tkq-gb-ten* s))
  (setq s (getreal (strcat "\nTi le <" (rtos *tkq-gb-tl* 2 0) ">: ")))
  (if (and s (> s 0)) (setq *tkq-gb-tl* s))
  (initget 6)
  (setq s (getint (strcat "\nSo dong <" (itoa *tkq-gb-rows*) ">: ")))
  (if s (setq *tkq-gb-rows* s))
  1
)

(defun tkq:gtt-init ( / s)
  (set_tile "error" "")
  (start_list "typ")
  (foreach s *tkq-typ-lbl* (add_list (tkq:u s)))
  (end_list)
  (set_tile "typ" (itoa (1- *tkq-gtt-typ*)))
  (set_tile "tl" (rtos *tkq-gtt-tl* 2 0))
)

(defun tkq:gtt-ok ( / a)
  (setq a (tk:num (get_tile "tl")))
  (if (or (null a) (<= a 0))
    (tkq:st "error" "T\\U+1EC9 l\\U+1EC7 ph\\U+1EA3i > 0.")
    (progn
      (setq *tkq-gtt-tl* a *tkq-gtt-typ* (1+ (atoi (get_tile "typ"))))
      (done_dialog 1)))
)

(defun tkq:gtt-cmd ( / s)
  (initget 6)
  (setq s (getint (strcat "\nLoai thanh TK_n (1-9) <" (itoa *tkq-gtt-typ*) ">: ")))
  (if (and s (<= s 9)) (setq *tkq-gtt-typ* s))
  (setq s (getreal (strcat "\nTi le <" (rtos *tkq-gtt-tl* 2 0) ">: ")))
  (if (and s (> s 0)) (setq *tkq-gtt-tl* s))
  1
)

;; text style bang goi (mac dinh "Thang - tieu de"): co san trong ban ve; neu la ten mac dinh
;; ma chua co thi nap tu Form_cad cung thu muc lisp ; de trong = dung style hien hanh
(defun tkq:sty-ensure ( / f n)
  (setq n (tkq:ls "sg"))
  (cond
    ((= n "") T)
    ((tblsearch "STYLE" n) T)
    ((equal (strcase n) (strcase (tkq:ls-def "sg")))
     (setq f (tkq:fc-find))
     (if (null f) (setq f (tkq:fc-ask)))
     (if f
       (progn (princ "\nDang nap textstyle tu Form_cad ...") (tkq:fc-import f)))
     (if (tblsearch "STYLE" n)
       T
       (progn
         (princ (strcat "\nKhong thay textstyle \"" n "\" (ban ve va Form_cad), dung style hien hanh."))
         nil)))
    (T (princ (strcat "\nKhong thay textstyle \"" n "\", dung style hien hanh.")) nil))
)

(defun c:GBTKTHANG ( / r p sc m ten oldten oldsty res)
  (setq *tk-old-err* *error* *error* tk:err)
  (setq r (tkq:dlg2 "gb_set" 'tkq:gb-init "(tkq:gb-ok)"))
  (if (null r) (setq r (tkq:gb-cmd)))
  (if (= r 1)
    (progn
      (tkq:sty-ensure)
      (initget 1)
      (setq p (getpoint "\nDiem dat bang thong ke (goc tren-trai): "))
      (if p
        (progn
          (setq sc (/ *tkq-gb-tl* 50.0) m *tkq-gb-rows*
                ten (if (= *tkq-gb-ten* "") "B\\U+1EA2NG TH\\U+1ED0NG K\\U+00CA" *tkq-gb-ten*)
                oldten *tkq-ten* oldsty *tkq-sty*)
          (setq *tkq-ten* ten *tkq-emp* T
                *tkq-sty* (tkq:sty1 "sg"))
          (setq res (vl-catch-all-apply 'tkq:table (list (trans p 1 0) (tkq:iota m) sc nil)))
          (setq *tkq-ten* oldten *tkq-emp* nil *tkq-sty* oldsty)
          (if (vl-catch-all-error-p res)
            (princ (strcat "\nLoi: " (vl-catch-all-message res)))
            (princ (strcat "\nDa goi bang thong ke " (itoa m) " dong, ti le " (rtos *tkq-gb-tl* 2 0) ".")))
        )
      )
    )
  )
  (setq *error* *tk-old-err*)
  (princ)
)

;; layer chu thuoc tinh (mac dinh G-text): co san -> dung ; ten mac dinh chua co -> nap tu Form_cad
;; cung thu muc lisp ; ten tuy chon chua co -> tu tao ; van khong co -> nil (dung layer + style hien hanh)
(defun tkq:txtlay-ensure ( / f n)
  (setq n (tkq:ls "lt"))
  (if (null (tblsearch "LAYER" n))
    (if (equal (strcase n) (strcase (tkq:ls-def "lt")))
      (progn
        (setq f (tkq:fc-find))
        (if f (progn (princ (strcat "\nDang nap layer " n " tu Form_cad ...")) (tkq:fc-import f))))
      (tkq:mklayer n)))
  (if (tblsearch "LAYER" n)
    n
    (progn
      (princ (strcat "\nKhong co layer " n " (ban ve va Form_cad), dung layer va text hien hanh."))
      nil))
)

(defun c:GTTTHANG ( / r nm sc p ip n tl)
  (setq *tk-old-err* *error* *error* tk:err)
  (setq r (tkq:dlg2 "gtt_set" 'tkq:gtt-init "(tkq:gtt-ok)"))
  (if (null r) (setq r (tkq:gtt-cmd)))
  (if (= r 1)
    (progn
      (setq nm (strcat "TK_" (itoa *tkq-gtt-typ*)) sc (/ *tkq-gtt-tl* 50.0))
      (if (tkq:fc-ensure (list nm))
        (progn
          (setq n 0 *tkq-defatt* T)
          ;; chu (thuoc tinh) luon o layer G-text ; neu khong co thi layer + textstyle hien hanh
          (setq tl (tkq:txtlay-ensure))
          (setq *tkq-txtlay* (if tl tl (getvar "CLAYER"))
                *tkq-txtsty* (tk:nz (tkq:sty1 "sa") (if tl nil (getvar "TEXTSTYLE"))))
          ;; diem pick = goc tren cung (dau x) cua o dau tien: goc block = diem pick + (11, -418) x ti le
          (while (setq p (getpoint (strcat "\nDiem dat " nm " (goc tren cung, dau x) <Enter = thoat>: ")))
            (setq p (trans p 1 0)
                  ip (list (+ (car p) (* sc 11.0)) (- (cadr p) (* sc 418.0)) 0.0))
            (tkq:mkins nm ip sc nil)
            (setq n (1+ n)))
          (setq *tkq-defatt* nil *tkq-txtlay* nil *tkq-txtsty* nil)
          (princ (strcat "\nDa goi " (itoa n) " thanh " nm "."))
        )
      )
    )
  )
  (setq *error* *tk-old-err*)
  (princ)
)

;; (KHONG them alias c:GBTKThang / c:GTTThang: AutoLISP khong phan biet hoa/thuong,
;;  dinh nghia lai se ghi de ham chinh thanh ham tu goi chinh no -> "internal stack limit reached")

;; chan doan: in thuoc tinh dong cua 1 block rai thep va ket qua nhan dang
(defun c:TKDYN ( / e o r p)
  (princ "\nChon 1 block rai thep (block 'Bo tri thep san', khong phai block TK_n cua bang): ")
  (if (and (setq e (car (entsel))) (= (cdr (assoc 0 (entget e))) "INSERT"))
    (progn
      (setq o (vlax-ename->vla-object e))
      (princ (strcat "\nBlock: " (vla-get-effectivename o) "  xoay = " (rtos (vla-get-rotation o) 2 4)))
      (if (= (vla-get-isdynamicblock o) :vlax-true)
        (foreach p (vlax-invoke o 'getdynamicblockproperties)
          (princ (strcat "\n  " (vla-get-propertyname p) " = "
                         (vl-princ-to-string (vlax-variant-value (vla-get-value p))))))
        (princ "\n  Khong phai block dong (neu day la block TK_n cua bang thong ke thi hay chon block rai thep tren mat bang)."))
      (if (setq r (tkq:read e))
        (princ (strcat "\n=> Nhan dang: TK_" (itoa (car (cadr r))) " D" (rtos (cadr (cadr r)) 2 0)
                       " L2=" (rtos (caddr (cadr r)) 2 0)
                       " mo1=" (rtos (nth 3 (cadr r)) 2 0) " mo2=" (rtos (nth 4 (cadr r)) 2 0)
                       " so thanh=" (rtos (caddr r) 2 0) " phuong " (nth 4 r)))
        (princ "\n=> Khong nhan dang duoc (can L1 L3 D1 D2 + thuoc tinh DKT)."))
    )
    (princ "\nKhong chon duoc block.")
  )
  (princ)
)

;;; ===========================================================================
;;; LENH TKGHEPKHUNG : ghep bang thong ke vao khung ban ve
;;;   BANG NHAN DUOC: bang do TKSANTHANG tao, va moi bang co block TK_1...TK_9 co net ke
;;;     ngang / doc (LINE, PLINE) - vi du bang cot, bang dam, bang ve tay.
;;;   TACH BANG: bang qua So dong toi da (setup TKSANTHANG) duoc tach truoc khi ghep.
;;;   Cach ghep giong VDsapxep (VEDAM): chon khung, chon diem dat, 2 bang / khung,
;;;   can giua theo phuong ngang, tu copy khung cho cac to tiep theo (xuong duoi).
;;;   THU TU GHEP cac bang: theo cai dat trong bang setup (*tkq-gord* *tkq-gxdir* *tkq-gydir*)
;;;   TEN BAN VE: sau khi chon khung -> chon TEXT ten ban ve:
;;;     - co chon text : hoi ten ban ve, ghi vao text do (copy text theo tung khung)
;;;     - Enter (khong chon text): neu khung co thuoc tinh TEN -> hoi ten va ghi vao thuoc tinh;
;;;       khung khong co thuoc tinh TEN = coi nhu khong co ten ban ve, bo qua ghi ten
;;; ===========================================================================
(defun tkq:sa (x) (vlax-safearray->list (if (= (type x) 'VARIANT) (vlax-variant-value x) x)))

(defun tkq:bb (e / o mn mx r)
  (setq o (vlax-ename->vla-object e))
  (setq r (vl-catch-all-apply '(lambda () (vla-getboundingbox o 'mn 'mx))))
  (if (not (vl-catch-all-error-p r))
    (progn
      (setq mn (tkq:sa mn) mx (tkq:sa mx))
      (list (car mn) (cadr mn) (car mx) (cadr mx)))
  )
)

(defun tkq:id (e / ed)
  (setq ed (entget e (list *tkq-app*)))
  (cdr (assoc 1000 (cdr (car (cdr (assoc -3 ed))))))
)

;; chia danh sach (da sap tang theo khoa) thanh cac cum: phan tu thuoc cum hien tai neu
;; khoa lech khoa dau cum <= tol. kf = ham lay khoa (quoted lambda / symbol)
(defun tkq:cluster (lst kf tol / it cur k0 res k)
  (foreach it lst
    (setq k (apply kf (list it)))
    (if (and cur (<= (abs (- k k0)) tol))
      (setq cur (append cur (list it)))
      (progn
        (if cur (setq res (append res (list cur))))
        (setq cur (list it) k0 k))))
  (if cur (setq res (append res (list cur))))
  res
)

;; sap xep cac bang ((bb ename-list) ...) theo thu tu ghep khung. bb = (minx miny maxx maxy)
;; *tkq-gord* 1 : het cot (tren xuong duoi) roi sang cot ke ben ; 2 : het hang (trai sang phai) roi xuong hang ke
;; *tkq-gxdir* 2 / *tkq-gydir* 2 : dao huong ngang / huong doc
(defun tkq:tsort (r sc / grp out cl)
  (if (= *tkq-gord* 2)
    (progn
      ;; theo hang: cum theo mep tren (tren -> duoi), trong hang sap theo mep trai
      (setq grp (tkq:cluster (vl-sort r '(lambda (a b) (> (cadddr (car a)) (cadddr (car b)))))
                             '(lambda (a) (cadddr (car a))) (* 1000.0 sc)))
      (if (= *tkq-gydir* 2) (setq grp (reverse grp)))
      (foreach cl grp
        (setq out (append out
          (vl-sort cl '(lambda (a b) (if (= *tkq-gxdir* 2)
                                       (> (car (car a)) (car (car b)))
                                       (< (car (car a)) (car (car b))))))))))
    (progn
      ;; theo cot: cum theo mep trai (trai -> phai), trong cot sap theo mep tren
      (setq grp (tkq:cluster (vl-sort r '(lambda (a b) (< (car (car a)) (car (car b)))))
                             '(lambda (a) (car (car a))) (* 2000.0 sc)))
      (if (= *tkq-gxdir* 2) (setq grp (reverse grp)))
      (foreach cl grp
        (setq out (append out
          (vl-sort cl '(lambda (a b) (if (= *tkq-gydir* 2)
                                       (< (cadddr (car a)) (cadddr (car b)))
                                       (> (cadddr (car a)) (cadddr (car b)))))))))))
  out
)

;; bbox cua 1 LINE
(defun tkq:lbb (e / ed p q)
  (setq ed (entget e) p (cdr (assoc 10 ed)) q (cdr (assoc 11 ed)))
  (list (min (car p) (car q)) (min (cadr p) (cadr q)) (max (car p) (car q)) (max (cadr p) (cadr q)))
)

;; 2 bbox cham / chong nhau (cho phep sai so tol)
(defun tkq:bbhit (a b tol)
  (and (<= (car a) (+ (caddr b) tol)) (<= (car b) (+ (caddr a) tol))
       (<= (cadr a) (+ (cadddr b) tol)) (<= (cadr b) (+ (cadddr a) tol)))
)

(defun tkq:bbun (a b)
  (list (min (car a) (car b)) (min (cadr a) (cadr b)) (max (caddr a) (caddr b)) (max (cadddr a) (cadddr b)))
)

;; khoang cach tu diem den bbox (0 neu nam trong)
(defun tkq:bbdist (pt bb / dx dy)
  (setq dx (max 0.0 (- (car bb) (car pt)) (- (car pt) (caddr bb)))
        dy (max 0.0 (- (cadr bb) (cadr pt)) (- (cadr pt) (cadddr bb))))
  (sqrt (+ (* dx dx) (* dy dy)))
)

;; tach cac doi tuong cung id thanh tung bang rieng (bang copy sang ccho khac van mang cung id):
;; cac LINE noi lien nhau = 1 bang ; TEXT / INSERT gan vao bang gan nhat. Tra ve ((bb ename-list) ...)
(defun tkq:split-tbl (ents tol / comps others e ed bb cur rest c pt best bd d res)
  (foreach e ents
    (setq ed (entget e))
    (if (= (cdr (assoc 0 ed)) "LINE")
      (progn
        (setq bb (tkq:lbb e) cur (cons bb (list e)) rest nil)
        (foreach c comps
          (if (tkq:bbhit (car c) bb tol)
            (setq cur (cons (tkq:bbun (car cur) (car c)) (append (cdr cur) (cdr c))))
            (setq rest (cons c rest))))
        (setq comps (cons cur rest)))
      (setq others (cons e others))))
  (foreach e others
    (setq pt (cdr (assoc 10 (entget e))) best nil bd nil)
    (if pt
      (foreach c comps
        (setq d (tkq:bbdist pt (car c)))
        (if (or (null bd) (< d bd)) (setq bd d best c))))
    (if best
      (setq comps (subst (cons (car best) (cons e (cdr best))) best comps))))
  (foreach c comps (setq res (cons (list (car c) (cdr c)) res)))
  res
)

;; them vao bang c = (bb ents) cac doi tuong KHONG co dau bang (TKQ_TBL) nhung nam tron ben trong
;; khung bang (vi du block TK_n / chu copy tu noi khac dan them vao bang) de di chuyen cung bang
(defun tkq:extra (c used / bb ss i e res)
  (setq bb (car c))
  (if (setq ss (ssget "_W" (list (- (car bb) 1.0) (- (cadr bb) 1.0) 0.0)
                            (list (+ (caddr bb) 1.0) (+ (cadddr bb) 1.0) 0.0)))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq e (ssname ss i) i (1+ i))
        (if (and (null (tkq:id e)) (not (member e (cadr c))) (not (member e used)))
          (setq res (cons e res))))))
  (list (car c) (append (cadr c) res))
)

;; gom bang theo id roi tach tung bang that su: ((bb ename-list) ...) sap theo thu tu ghep khung
(defun tkq:nlines (ents / n e)
  (setq n 0)
  (foreach e ents (if (= (cdr (assoc 0 (entget e))) "LINE") (setq n (1+ n))))
  n
)

(defun tkq:tbls (ss sc / i e id g a r c r2 used x real orph o host skipped bb ctr)
  (setq i 0)
  (repeat (sslength ss)
    (setq e (ssname ss i) i (1+ i))
    (if (setq id (tkq:id e))
      (if (setq a (assoc id g))
        (setq g (subst (cons id (cons e (cdr a))) a g))
        (setq g (cons (list id e) g)))))
  (foreach a g
    (foreach c (tkq:split-tbl (cdr a) 1.0)
      (setq r (cons c r))))
  ;; bang that = co khung (>= 12 net ke). Manh nho (vd. hang copy co dau bang nhung khong co khung)
  ;; khong tinh la bang: neu nam trong khung 1 bang that thi di cung bang do, con lai bo qua
  (foreach c r
    (if (>= (tkq:nlines (cadr c)) 12) (setq real (cons c real)) (setq orph (cons c orph))))
  (setq skipped 0)
  (foreach o orph
    (setq bb (car o)
          ctr (list (/ (+ (car bb) (caddr bb)) 2.0) (/ (+ (cadr bb) (cadddr bb)) 2.0))
          host nil)
    (foreach c real
      (if (tkq:bbhit (car c) (list (car ctr) (cadr ctr) (car ctr) (cadr ctr)) 0.0) (setq host c)))
    (if host
      (setq real (subst (list (car host) (append (cadr host) (cadr o))) host real))
      (setq skipped (1+ skipped))))
  (if (> skipped 0)
    (princ (strcat "\nBo qua " (itoa skipped) " manh nho khong co khung bang (vd. hang TK_n copy ra ngoai bang) - dat chung vao trong khung bang roi chay lai neu muon ghep cung.")))
  (foreach c real
    (setq x (tkq:extra c used))
    (setq used (append (cadr x) used))
    (setq r2 (cons x r2)))
  (if r2 (tkq:tsort r2 sc))
)

;; vung ve ben trong khung = hinh chu nhat kin nho nhat (>= 30% dien tich lon nhat) trong block khung
(defun tkq:d2 (l / r)
  (foreach x l
    (if (not (vl-some '(lambda (y) (if (< (abs (- x y)) 0.5) 1)) r)) (setq r (cons x r))))
  (length r)
)

(defun tkq:rect-pl (ed / pts xs ys)
  (setq pts (mapcar 'cdr (vl-remove-if-not '(lambda (a) (= (car a) 10)) ed)))
  (if (= (length pts) 4)
    (progn
      (setq xs (mapcar 'car pts) ys (mapcar 'cadr pts))
      (if (and (= (tkq:d2 xs) 2) (= (tkq:d2 ys) 2))
        (list (apply 'min xs) (apply 'min ys) (apply 'max xs) (apply 'max ys))))
  )
)

(defun tkq:area (r) (* (- (caddr r) (car r)) (- (cadddr r) (cadr r))))

(defun tkq:blk-rects (nm / e ed r rc)
  (setq e (cdr (assoc -2 (tblsearch "BLOCK" nm))))
  (while e
    (setq ed (entget e))
    (if (and (= (cdr (assoc 0 ed)) "LWPOLYLINE") (= 1 (logand 1 (cdr (assoc 70 ed)))))
      (if (setq rc (tkq:rect-pl ed)) (setq r (cons rc r))))
    (setq e (entnext e))
  )
  r
)

(defun tkq:frame-rc (fe / ed nm bp ins sx sy rs mx cand r best p1 p2)
  (setq ed (entget fe))
  (if (= (cdr (assoc 0 ed)) "INSERT")
    (progn
      (setq nm (cdr (assoc 2 ed)) bp (cdr (assoc 10 (tblsearch "BLOCK" nm)))
            ins (cdr (assoc 10 ed))
            sx (cond ((cdr (assoc 41 ed))) (1 1.0)) sy (cond ((cdr (assoc 42 ed))) (1 1.0))
            rs (tkq:blk-rects nm))
      (if rs
        (progn
          (setq mx (apply 'max (mapcar 'tkq:area rs)))
          (foreach r rs (if (>= (tkq:area r) (* 0.3 mx)) (setq cand (cons r cand))))
          (setq best (car (vl-sort cand '(lambda (a b) (< (tkq:area a) (tkq:area b))))))
          (setq p1 (list (+ (car ins) (* sx (- (car best) (car bp)))) (+ (cadr ins) (* sy (- (cadr best) (cadr bp)))))
                p2 (list (+ (car ins) (* sx (- (caddr best) (car bp)))) (+ (cadr ins) (* sy (- (cadddr best) (cadr bp)))))
          )
          (list (min (car p1) (car p2)) (min (cadr p1) (cadr p2)) (max (car p1) (car p2)) (max (cadr p1) (cadr p2)))
        )
      )
    )
  )
)

;; liet ke net dung (x-the-gioi span-y) trong block nm (de tim mep trai khung ten ben phai)
(defun tkq:vlines (nm ax bx ay by dep / e ed ty p q pts r bp2 ins sx2 sy2 nm2 ang)
  (setq e (cdr (assoc -2 (tblsearch "BLOCK" nm))))
  (while e
    (setq ed (entget e) ty (cdr (assoc 0 ed)))
    (cond
      ((= ty "LINE")
       (setq p (cdr (assoc 10 ed)) q (cdr (assoc 11 ed)))
       (if (< (abs (- (car p) (car q))) 0.01)
         (setq r (cons (list (+ ax (* bx (car p))) (abs (* by (- (cadr q) (cadr p))))) r))))
      ((= ty "LWPOLYLINE")
       (setq pts (mapcar 'cdr (vl-remove-if-not '(lambda (a) (= (car a) 10)) ed)))
       (if (and (> (length pts) 2) (= 1 (logand 1 (cond ((cdr (assoc 70 ed))) (1 0)))))
         (setq pts (append pts (list (car pts)))))
       (while (cdr pts)
         (setq p (car pts) q (cadr pts))
         (if (< (abs (- (car p) (car q))) 0.01)
           (setq r (cons (list (+ ax (* bx (car p))) (abs (* by (- (cadr q) (cadr p))))) r)))
         (setq pts (cdr pts))))
      ((and (= ty "INSERT") (< dep 3))
       (setq ang (cond ((cdr (assoc 50 ed))) (1 0.0)))
       (if (< (abs ang) 0.000001)
         (progn
           (setq nm2 (cdr (assoc 2 ed)) ins (cdr (assoc 10 ed)) bp2 (cdr (assoc 10 (tblsearch "BLOCK" nm2)))
                 sx2 (cond ((cdr (assoc 41 ed))) (1 1.0)) sy2 (cond ((cdr (assoc 42 ed))) (1 1.0)))
           (if (and bp2 (tblsearch "BLOCK" nm2))
             (setq r (append (tkq:vlines nm2 (+ ax (* bx (- (car ins) (* sx2 (car bp2))))) (* bx sx2)
                                         (+ ay (* by (- (cadr ins) (* sy2 (cadr bp2))))) (* by sy2) (1+ dep))
                             r)))))))
    (setq e (entnext e))
  )
  r
)

;; mep phai vung ve = mep trai khung ten (net dung cao >= 85% khung, nam nua phai)
(defun tkq:right (fe rc / best w h ed nm bp ins sx sy lst it)
  (setq best (caddr rc) w (- (caddr rc) (car rc)) h (- (cadddr rc) (cadr rc)) ed (entget fe))
  (if (= (cdr (assoc 0 ed)) "INSERT")
    (progn
      (setq nm (cdr (assoc 2 ed)) bp (cdr (assoc 10 (tblsearch "BLOCK" nm))) ins (cdr (assoc 10 ed))
            sx (cond ((cdr (assoc 41 ed))) (1 1.0)) sy (cond ((cdr (assoc 42 ed))) (1 1.0)))
      (setq lst (vl-catch-all-apply 'tkq:vlines
                  (list nm (- (car ins) (* sx (car bp))) sx (- (cadr ins) (* sy (cadr bp))) sy 0)))
      (if (and lst (not (vl-catch-all-error-p lst)))
        (foreach it lst
          (if (and (>= (cadr it) (* 0.85 h))
                   (> (car it) (+ (car rc) (* 0.5 w)))
                   (< (car it) (- (caddr rc) (* 0.01 w)))
                   (< (car it) best))
            (setq best (car it)))))
    )
  )
  best
)

;; tang so cuoi chuoi them k (KT:01 -> KT:02)
(defun tkq:inc (s k / n i j d)
  (setq n (strlen s) i n)
  (while (and (> i 0) (wcmatch (substr s i 1) "#")) (setq i (1- i)))
  (if (or (= i n) (= k 0))
    s
    (progn
      (setq d (substr s (1+ i)) j (+ (atoi d) k))
      (setq d (itoa j))
      (while (< (strlen d) (- n i)) (setq d (strcat "0" d)))
      (strcat (substr s 1 i) d))
  )
)

;; dat TEN (ten ban ve) va tang SO (so to) cho khung ; ten = nil -> khong ghi ten
(defun tkq:frame-att (ob ten k so0 / lst a tg)
  (setq lst (vl-catch-all-apply 'vlax-invoke (list ob 'getattributes)))
  (if (listp lst)
    (foreach a lst
      (setq tg (strcase (vla-get-tagstring a)))
      (cond
        ((and (= tg "TEN") ten (/= ten "")) (vla-put-textstring a ten))
        ((and (= tg "SO") (= (type so0) 'STR)) (vla-put-textstring a (tkq:inc so0 k)))
      )
    )
  )
)

(defun tkq:move (e dx dy / o)
  (setq o (vlax-ename->vla-object e))
  (vla-move o (vlax-3d-point 0.0 0.0 0.0) (vlax-3d-point dx dy 0.0))
)

;; chon 1 TEXT/MTEXT lam o ghi ten ban ve ; Enter (hoac khong chon duoc) = nil
(defun tkq:pick-text (msg / s r ty)
  (while (null r)
    (setq s (entsel msg))
    (cond
      ((null s) (setq r 'none))
      ((member (setq ty (cdr (assoc 0 (entget (car s))))) '("TEXT" "MTEXT"))
       (setq r (car s)))
      (T (princ "\nDoi tuong da chon khong phai TEXT/MTEXT, chon lai."))))
  (if (= r 'none) nil r)
)

;; noi dung hien tai cua text/mtext (chuoi, "" neu khong doc duoc)
(defun tkq:txtval (e)
  (tk:nz (cdr (assoc 1 (entget e))) "")
)

;; ghi chuoi vao doi tuong text/mtext (vla object)
(defun tkq:put-text (o str)
  (vl-catch-all-apply 'vla-put-textstring (list o str))
)

;; ---------------------------------------------------------------------------
;; Khung mac dinh KHUNG LAM VIEC (giong VCghep cua lisp cot)
;; *tkq-dfx* *tkq-dfy* = diem canh giua cua chu ten ban ve, tinh tu goc duoi-trai khung o ti le 1/50
;; ---------------------------------------------------------------------------
(setq *tkq-dfblk* "KHUNG LAM VIEC" *tkq-dfsty* "Thang - Tieu De"
      *tkq-dfttl* "TH\\U+1ED0NG K\\U+00CA TH\\U+00C9P" *tkq-dfct* "CHI TI\\U+1EBET C\\U+1ED8T"
      *tkq-dfx* 19653.7 *tkq-dfy* 6780.5)
(if (null *tkq-kdir*) (setq *tkq-kdir* "Ngang"))

(defun tkq:inpaper ()
  (and (= (getvar "TILEMODE") 0) (= (getvar "CVPORT") 1)))

(defun tkq:df-file ( / dirs d p r)
  (foreach d *tkq-lsp-names*
    (if (and (null p) (setq r (findfile d))) (setq p (vl-filename-directory r))))
  (setq r nil
        dirs (list *tkq-dir* p (tkq:reg-get) (getvar "DWGPREFIX")
                   "E:/00. AUTOCAD + ZWCAD/01. Form cad" "D:/MR.THANG/14. Thu vien/01. Form cad"))
  (foreach d dirs
    (if (and (null r) d (/= d ""))
      (setq r (findfile (strcat (tkq:dnorm d) "Form_cad.dwg")))))
  (if (null r) (setq r (findfile "Form_cad.dwg")))
  (if (null r) (setq r (tkq:fc-find)))
  (if r (vl-string-translate "\\" "/" r)))

;; nap khung + text style tu Form_cad khi ban ve chua co. Tra ve T neu co block khung
(defun tkq:df-import ( / f b n)
  (if (or (not (tblsearch "BLOCK" *tkq-dfblk*)) (not (tblsearch "STYLE" *tkq-dfsty*)))
    (progn
      (setq f (tkq:df-file))
      (if (and (null f) (not (tblsearch "BLOCK" *tkq-dfblk*))) (setq f (tkq:fc-ask)))
      (if (and f (/= (strcase (vl-filename-base f)) (strcase (vl-filename-base (getvar "DWGNAME")))))
        (progn
          (princ (strcat "\nLay khung mac dinh tu " f))
          (setq b (vl-filename-base f) n 0)
          (if (tblsearch "BLOCK" b)
            (vl-catch-all-apply '(lambda () (command "_.-purge" "_b" b "_n"))))
          (while (and (> (getvar "CMDACTIVE") 0) (< n 5)) (command "") (setq n (1+ n)))
          (vl-catch-all-apply 'tkq:fc-import (list f))))))
  (if (tblsearch "BLOCK" *tkq-dfblk*) T))

;; chen khung mac dinh, goc duoi-trai tai pt (WCS), rong 21000 x ti le/50 ; TEN trong, SO = KT:01
(defun tkq:df-frame (pt sc / doc sp o b k en a av)
  (setq doc (vla-get-activedocument (vlax-get-acad-object))
        sp (if (tkq:inpaper) (vla-get-paperspace doc) (vla-get-modelspace doc))
        o (vla-insertblock sp (vlax-3d-point 0.0 0.0 0.0) *tkq-dfblk* 1.0 1.0 1.0 0.0)
        b (tkq:bb (vlax-vla-object->ename o)))
  (vla-delete o)
  (setq k (/ (* 21000.0 sc) (- (caddr b) (car b)))
        o (vla-insertblock sp (vlax-3d-point (- (car pt) (* k (car b))) (- (cadr pt) (* k (cadr b))) 0.0)
                           *tkq-dfblk* k k k 0.0))
  (if (tblsearch "LAYER" "G-Khung") (vl-catch-all-apply 'vla-put-layer (list o "G-Khung")))
  (setq en (vlax-vla-object->ename o) a (entnext en))
  (while (and a (= (cdr (assoc 0 (setq av (entget a)))) "ATTRIB"))
    (cond ((= (strcase (cdr (assoc 2 av))) "TEN") (entmod (subst '(1 . "") (assoc 1 av) av)))
          ((= (strcase (cdr (assoc 2 av))) "SO") (entmod (subst '(1 . "KT:01") (assoc 1 av) av))))
    (setq a (entnext a)))
  (entupd en)
  en)

;; vung ve du phong cho khung mac dinh: khoang rong nhat giua cac net dai cua block
(defun tkq:df-segs (nm / e ed ty v r ly i g)
  (setq e (cdr (assoc -2 (tblsearch "BLOCK" nm))))
  (while e
    (setq ed (entget e) ty (cdr (assoc 0 ed)) ly (strcase (cdr (assoc 8 ed))) v nil)
    (cond
      ((= ty "LINE") (setq r (cons (list (cdr (assoc 10 ed)) (cdr (assoc 11 ed)) ly) r)))
      ((= ty "LWPOLYLINE")
       (foreach g ed (if (= (car g) 10) (setq v (append v (list (cdr g))))))
       (if (= (logand (cdr (assoc 70 ed)) 1) 1) (setq v (append v (list (car v)))))
       (setq i 0)
       (repeat (max 0 (1- (length v)))
         (setq r (cons (list (nth i v) (nth (1+ i) v) ly) r) i (1+ i)))))
    (setq e (entnext e)))
  r)

(defun tkq:df-gap (l / x a r best)
  (setq best 0.0)
  (foreach x (vl-sort l '<)
    (if (and a (> (- x a) best)) (setq best (- x a) r (list a x)))
    (setq a x))
  r)

(defun tkq:df-area (frm / ed nm sg s xs ys x0 x1 y0 y1 w h gx gy ip sx sy bp fb p q fw fh)
  (setq ed (entget frm) nm (cdr (assoc 2 ed)) sg (tkq:df-segs nm))
  (foreach s sg
    (foreach p (list (car s) (cadr s))
      (setq x0 (if x0 (min x0 (car p)) (car p)) x1 (if x1 (max x1 (car p)) (car p))
            y0 (if y0 (min y0 (cadr p)) (cadr p)) y1 (if y1 (max y1 (cadr p)) (cadr p)))))
  (if sg
    (progn
      (setq w (- x1 x0) h (- y1 y0))
      (foreach s sg
        (if (/= (caddr s) "DEFPOINTS")
          (progn
            (setq p (car s) q (cadr s))
            (if (and (equal (car p) (car q) 1.0) (>= (abs (- (cadr p) (cadr q))) (* 0.75 h))) (setq xs (cons (car p) xs)))
            (if (and (equal (cadr p) (cadr q) 1.0) (>= (abs (- (car p) (car q))) (* 0.6 w))) (setq ys (cons (cadr p) ys))))))
      (setq gx (tkq:df-gap xs) gy (tkq:df-gap ys))))
  (if (and gx gy (> (- (cadr gx) (car gx)) (* 0.4 w)) (> (- (cadr gy) (car gy)) (* 0.4 h)))
    (progn
      (setq ip (cdr (assoc 10 ed)) sx (cdr (assoc 41 ed)) sy (cdr (assoc 42 ed))
            bp (cdr (assoc 10 (tblsearch "BLOCK" nm)))
            p (list (+ (car ip) (* sx (- (car gx) (car bp)))) (+ (cadr ip) (* sy (- (car gy) (cadr bp)))))
            q (list (+ (car ip) (* sx (- (cadr gx) (car bp)))) (+ (cadr ip) (* sy (- (cadr gy) (cadr bp))))))
      (list (min (car p) (car q)) (min (cadr p) (cadr q)) (max (car p) (car q)) (max (cadr p) (cadr q))))
    ;; du phong: le trai 25, con lai 10 tren khung A3 420x297
    (progn
      (setq fb (tkq:bb frm) fw (- (caddr fb) (car fb)) fh (- (cadddr fb) (cadr fb)))
      (list (+ (car fb) (* fw (/ 25.0 420.0))) (+ (cadr fb) (* fh (/ 10.0 297.0)))
            (- (caddr fb) (* fw (/ 10.0 420.0))) (- (cadddr fb) (* fh (/ 10.0 297.0)))))))

(defun tkq:isdfblk (fe / ed)
  (setq ed (entget fe))
  (and (= (cdr (assoc 0 ed)) "INSERT") (= (strcase (cdr (assoc 2 ed))) *tkq-dfblk*)))

;; vung ve cua khung: nhan dien tu block -> (khung mac dinh) theo net dai -> chon 2 goc
(defun tkq:khung-rc (fe / rc p1 p2)
  (setq rc (tkq:frame-rc fe))
  (if (and (null rc) (tkq:isdfblk fe)) (setq rc (tkq:df-area fe)))
  (if (null rc)
    (progn
      (princ "\nKhong nhan dien duoc vung trong cua khung - chon 2 goc vung ve: ")
      (setq p1 (getpoint "\nGoc 1: "))
      (if p1 (setq p2 (getcorner p1 "\nGoc 2: ")))
      (if (and p1 p2)
        (setq p1 (trans p1 1 0) p2 (trans p2 1 0)
              rc (list (min (car p1) (car p2)) (min (cadr p1) (cadr p2))
                       (max (car p1) (car p2)) (max (cadr p1) (cadr p2)))))))
  rc)

;; khung da co ten ban ve ghi trong thuoc tinh *TEN* hay chua
(defun tkq:df-hasten (frm / a av r)
  (setq a (entnext frm))
  (while (and a (= (cdr (assoc 0 (setq av (entget a)))) "ATTRIB"))
    (if (and (wcmatch (strcase (cdr (assoc 2 av))) "*TEN*")
             (not (member (vl-string-trim " " (cdr (assoc 1 av))) '("" "-" "TENBANVE"))))
      (setq r T))
    (setq a (entnext a)))
  r)

;; chu co san trong o ten ban ve cua khung mac dinh
(defun tkq:df-ttlfind (frm / b k x y ss i en p c r)
  (setq b (tkq:bb frm) k (/ (- (caddr b) (car b)) 21000.0)
        x (+ (car b) (* *tkq-dfx* k)) y (+ (cadr b) (* *tkq-dfy* k))
        ss (ssget "_X" (list '(0 . "TEXT,MTEXT") (cons 410 (if (tkq:inpaper) (getvar "CTAB") "Model"))))
        i 0)
  (if ss
    (repeat (sslength ss)
      (setq en (ssname ss i) i (1+ i))
      (if (null r)
        (progn
          (setq p (cdr (assoc 10 (entget en))))
          (if (and (<= (- x (* 3000.0 k)) (car p) (+ x (* 1100.0 k))) (<= (- y (* 600.0 k)) (cadr p) (+ y (* 600.0 k))))
            (if (and (setq c (tkq:bb en))
                     (<= (abs (- (/ (+ (car c) (caddr c)) 2.0) x)) (* 1100.0 k))
                     (<= (abs (- (/ (+ (cadr c) (cadddr c)) 2.0) y)) (* 320.0 k)))
              (setq r en)))))))
  r)

(defun tkq:df-ttlnew (frm / b k p)
  (setq b (tkq:bb frm) k (/ (- (caddr b) (car b)) 21000.0)
        p (list (+ (car b) (* *tkq-dfx* k)) (+ (cadr b) (* *tkq-dfy* k)) 0.0))
  (if (entmake (list '(0 . "TEXT") '(100 . "AcDbEntity") '(8 . "G-Text") '(100 . "AcDbText")
                     (cons 10 p) (cons 40 (* 110.0 k)) (cons 1 *tkq-dfttl*) '(41 . 0.8)
                     (cons 7 (if (tblsearch "STYLE" *tkq-dfsty*) *tkq-dfsty* (getvar "TEXTSTYLE")))
                     '(72 . 1) (cons 11 p) '(100 . "AcDbText") '(73 . 0)))
    (entlast)))

(defun tkq:df-isttl (s)
  (if (= (type s) 'STR)
    (progn
      (setq s (strcase (vl-string-trim " " s)))
      (or (and (<= (strlen s) (strlen *tkq-dfttl*)) (wcmatch s "TH*NG K* TH*P"))
          (and (<= (strlen s) (strlen *tkq-dfct*)) (wcmatch s "CHI TI*T C*T"))))))

;; doi noi dung chu, giu nguyen tam chu theo phuong ngang
(defun tkq:df-settxt (en str / ed b0 b1)
  (setq b0 (tkq:bb en) ed (entget en))
  (entmod (subst (cons 1 str) (assoc 1 ed) ed))
  (entupd en)
  (if (and b0 (setq b1 (tkq:bb en)))
    (vla-move (vlax-ename->vla-object en)
              (vlax-3d-point (/ (+ (car b1) (caddr b1)) 2.0) 0.0 0.0)
              (vlax-3d-point (/ (+ (car b0) (caddr b0)) 2.0) 0.0 0.0))))

;; ---------------------------------------------------------------------------
;; Bang thong ke BAT KY co block TK_1 ... TK_9 (khong can dau TKQ_TBL):
;; tu moi block TK_n lan theo cac net ke ngang / doc (LINE, LWPOLYLINE) noi lien nhau
;; ---------------------------------------------------------------------------
(defun tkq:gx-list (ss / i r)
  (if ss
    (progn
      (setq i (sslength ss))
      (while (> i 0) (setq i (1- i) r (cons (ssname ss i) r)))))
  r)

(defun tkq:gx-space () (if (tkq:inpaper) (getvar "CTAB") "Model"))

(defun tkq:gx-istk (e / ed)
  (setq ed (entget e))
  (and (= (cdr (assoc 0 ed)) "INSERT")
       (wcmatch (strcase (cdr (assoc 2 ed))) "TK_[1-9],TK_[1-9]_*")))

;; diem pt nam trong hop b (sai so tol)
(defun tkq:gx-in (pt b tol)
  (and (<= (- (car b) tol) (car pt) (+ (caddr b) tol))
       (<= (- (cadr b) tol) (cadr pt) (+ (cadddr b) tol))))

(defun tkq:gx-mid (b) (list (/ (+ (car b) (caddr b)) 2.0) (/ (+ (cadr b) (cadddr b)) 2.0)))

;; doan ngang / doc -> (hop ename "H"/"V") ; doan xien -> nil
(defun tkq:gx-seg (p q e / dx dy)
  (setq dx (abs (- (car p) (car q))) dy (abs (- (cadr p) (cadr q))))
  (if (or (and (<= dy 0.5) (> dx 0.5)) (and (<= dx 0.5) (> dy 0.5)))
    (list (list (min (car p) (car q)) (min (cadr p) (cadr q)) (max (car p) (car q)) (max (cadr p) (cadr q)))
          e (if (> dx dy) "H" "V"))))

;; cac doan ngang / doc cua 1 LINE / LWPOLYLINE
(defun tkq:gx-esegs (e / ed ty pts v s r el)
  (setq ed (entget e) ty (cdr (assoc 0 ed)))
  (cond
    ((= ty "LINE") (setq pts (list (cdr (assoc 10 ed)) (cdr (assoc 11 ed)))))
    ((= ty "LWPOLYLINE")
     (setq el (cond ((cdr (assoc 38 ed))) (T 0.0)))
     (foreach v ed
       (if (= (car v) 10)
         (setq pts (cons (trans (list (cadr v) (caddr v) el) e 0) pts))))
     (if (and pts (= 1 (logand 1 (cdr (assoc 70 ed))))) (setq pts (cons (last pts) pts)))))
  (while (cdr pts)
    (if (setq s (tkq:gx-seg (car pts) (cadr pts) e)) (setq r (cons s r)))
    (setq pts (cdr pts)))
  r)

;; tat ca doan ngang / doc cua khong gian sp
(defun tkq:gx-pool (sp / e s r)
  (foreach e (tkq:gx-list (ssget "_X" (list '(0 . "LINE,LWPOLYLINE") (cons 410 sp))))
    (foreach s (tkq:gx-esegs e) (setq r (cons s r))))
  r)

;; cac doan noi lien voi doan seed (dung lai khi qua 1500 doan = khong phai bang)
(defun tkq:gx-flood (seed pool / q res f s rest n)
  (setq q (list seed) pool (vl-remove seed pool) n 0)
  (while (and q (<= n 1500))
    (setq f (car q) q (cdr q) res (cons f res) rest nil n (1+ n))
    (foreach s pool
      (if (tkq:bbhit (car f) (car s) 2.0)
        (setq q (cons s q))
        (setq rest (cons s rest))))
    (setq pool rest))
  res)

;; so duong ke loai kind ("H"/"V") co tong chieu dai >= lmin (cong cac doan cung toa do)
(defun tkq:gx-nline (cl kind lmin / s k a acc n c)
  (foreach s cl
    (if (= (caddr s) kind)
      (progn
        (if (= kind "H")
          (setq k (rtos (cadr (car s)) 2 0) c (- (caddr (car s)) (car (car s))))
          (setq k (rtos (car (car s)) 2 0) c (- (cadddr (car s)) (cadr (car s)))))
        (if (setq a (assoc k acc))
          (setq acc (subst (cons k (+ (cdr a) c)) a acc))
          (setq acc (cons (cons k c) acc))))))
  (setq n 0)
  (foreach a acc (if (>= (cdr a) lmin) (setq n (1+ n))))
  n)

;; bang chua diem pt: thu lan luot cac net doc ben trai (gan nhat truoc).
;; Tra ve (hop cac-doan) neu la bang moi, T neu thuoc bang da tim, nil neu khong thay.
;; Bang = >= 3 net ngang dai >= 60% be rong va >= 5 net doc dai >= 60% chieu cao.
;; Dung bien pool / okseg / badseg cua tkq:gx-tables
(defun tkq:gx-find (pt / cand s try cl b r)
  (foreach s pool
    (if (and (= (caddr s) "V")
             (<= (car (car s)) (+ (car pt) 1.0))
             (<= (- (cadr (car s)) 1.0) (cadr pt) (+ (cadddr (car s)) 1.0)))
      (setq cand (cons s cand))))
  (setq cand (vl-sort cand '(lambda (a b) (> (car (car a)) (car (car b))))) try 0)
  (while (and (null r) cand (< try 8))
    (setq s (car cand) cand (cdr cand))
    (cond
      ((member s okseg) (setq r T))
      ((member s badseg))
      (T
       (setq try (1+ try) cl (tkq:gx-flood s pool) b nil)
       (foreach s cl (setq b (if b (tkq:bbun b (car s)) (car s))))
       (if (and (<= (length cl) 1500)
                (tkq:gx-in pt b 1.0)
                (>= (tkq:gx-nline cl "H" (* 0.6 (- (caddr b) (car b)))) 3)
                (>= (tkq:gx-nline cl "V" (* 0.6 (- (cadddr b) (cadr b)))) 5))
         (setq r (list b cl))
         (setq badseg (append cl badseg))))))
  r)

;; ss = tap quet (nil = tat ca) ; tbs = cac bang co dau TKQ_TBL da nhan dang.
;; Tra ve cac bang con lai co block TK_n: ((hop ename-list) ...) ; hop = khung net ke
(defun tkq:gx-tables (ss tbs / sp e c s used tks pool okseg badseg f found keep o b inner
                          items it ed p w h gap top more ents res loose)
  (setq sp (tkq:gx-space))
  (foreach c tbs (setq used (append (cadr c) used)))
  (foreach e (tkq:gx-list (if ss ss (ssget "_X" (list '(0 . "INSERT") '(2 . "TK_*") (cons 410 sp)))))
    (if (and (tkq:gx-istk e) (not (member e used))) (setq tks (cons e tks))))
  (if tks
    (progn
      (princ "\nDang nhan dang bang co block TK_n ...")
      (setq pool (tkq:gx-pool sp))
      (foreach e tks
        (setq f nil)
        (if (setq b (tkq:bb e)) (setq f (tkq:gx-find (tkq:gx-mid b))))
        (if (null f) (setq f (tkq:gx-find (trans (cdr (assoc 10 (entget e))) e 0))))
        (if (listp f)
          (if f
            (progn
              (setq okseg (append (cadr f) okseg))
              ;; trung voi bang TKQ_TBL (quet thieu) thi bo
              (if (not (vl-some '(lambda (s) (member (cadr s) used)) (cadr f)))
                (setq found (cons f found)))))))))
  ;; bo cum net bao trum bang khac (khung ban ve da explode)
  (foreach c found
    (setq inner nil)
    (foreach o (append found tbs)
      (setq b (car o))
      (if (and (not (equal c o))
               (tkq:gx-in (list (car b) (cadr b)) (car c) 0.0)
               (tkq:gx-in (list (caddr b) (cadddr b)) (car c) 0.0))
        (setq inner T)))
    (if (not inner) (setq keep (cons c keep))))
  ;; net ke cua tung bang
  (setq found nil)
  (foreach c keep
    (setq ents nil)
    (foreach s (cadr c)
      (if (not (member (cadr s) used))
        (setq used (cons (cadr s) used) ents (cons (cadr s) ents))))
    (setq found (cons (list (car c) ents) found)))
  ;; cac doi tuong quanh bang: (hop ename loai)
  (if found
    (foreach e (tkq:gx-list (ssget "_X" (list (cons 410 sp))))
      (setq ed (entget e) p (cdr (assoc 10 ed)))
      (if (and p (/= (cdr (assoc 0 ed)) "VIEWPORT") (not (member e used)))
        (progn
          (setq p (trans p (if (member (cdr (assoc 0 ed)) '("TEXT" "INSERT" "CIRCLE" "ARC" "SOLID" "HATCH")) e 0) 0))
          (if (vl-some '(lambda (c / b w)
                          (setq b (car c) w (- (caddr b) (car b)))
                          (tkq:gx-in p (list (- (car b) (* 0.3 w)) (- (cadr b) (* 0.3 w))
                                             (+ (caddr b) (* 0.3 w)) (+ (cadddr b) (* 0.3 w))) 0.0))
                       found)
            (if (setq b (tkq:bb e))
              (setq items (cons (list b e (cdr (assoc 0 ed))) items))))))))
  ;; 1) doi tuong nam trong khung net ke (khong lon hon bang)
  (foreach c found
    (setq b (car c) w (- (caddr b) (car b)) h (- (cadddr b) (cadr b)) ents (cadr c))
    (foreach it items
      (if (and (not (member (cadr it) used))
               (tkq:gx-in (tkq:gx-mid (car it)) b 1.0)
               (<= (- (caddr (car it)) (car (car it))) (* 1.05 w))
               (<= (- (cadddr (car it)) (cadr (car it))) (* 1.05 h)))
        (setq used (cons (cadr it) used) ents (cons (cadr it) ents))))
    (setq res (cons (list b ents) res)))
  ;; 2) chu tieu de ngay phia tren bang (cach <= 5% be rong, cao toi da 20% be rong)
  (setq found res res nil)
  (foreach c found
    (setq b (car c) w (- (caddr b) (car b)) gap (* 0.05 w) top (cadddr b) ents (cadr c) more T)
    (while more
      (setq more nil)
      (foreach it items
        (setq p (tkq:gx-mid (car it)))
        (if (and (member (caddr it) '("TEXT" "MTEXT"))
                 (not (member (cadr it) used))
                 (<= (car b) (car p) (caddr b))
                 (> (cadr p) (cadddr b))
                 (<= (cadr (car it)) (+ top gap))
                 (<= (cadddr (car it)) (+ (cadddr b) (* 0.2 w))))
          (setq used (cons (cadr it) used) ents (cons (cadr it) ents)
                top (max top (cadddr (car it))) more T))))
    (setq res (cons (list b ents) res)))
  ;; bao block TK_n khong nam trong bang nao
  (setq loose 0)
  (foreach e tks
    (if (not (member e used)) (setq loose (1+ loose))))
  (if (> loose 0)
    (princ (strcat "\nCanh bao: " (itoa loose) " block TK_n khong nam trong bang co net ke -> khong ghep.")))
  res)

;; ---------------------------------------------------------------------------
;; Tu tach bang qua so dong toi da khi ghep khung (setup TKSANTHANG, muc Tach bang)
;; Moi bang moi lap lai tieu de ; ten cau kien bi cat doi thi chep sang ca 2 bang
;; ---------------------------------------------------------------------------
(defun tkq:sp-copy (e) (vlax-vla-object->ename (vla-copy (vlax-ename->vla-object e))))

;; doi 2 dau mut cua LINE
(defun tkq:sp-line (e x1 y1 x2 y2 / ed)
  (setq ed (entget e)
        ed (subst (list 10 x1 y1 (cadddr (assoc 10 ed))) (assoc 10 ed) ed)
        ed (subst (list 11 x2 y2 (cadddr (assoc 11 ed))) (assoc 11 ed) ed))
  (entmod ed))

;; PLINE ke bang -> cac LINE roi de cat theo dong. Tra ve ds LINE ; nil = co doan xien / cung (giu nguyen)
(defun tkq:sp-explode (e / ed el pts v r p q xd base ok)
  (setq ed (entget e) el (cond ((cdr (assoc 38 ed))) (T 0.0)) ok T)
  (foreach v ed
    (cond ((= (car v) 10) (setq pts (cons (trans (list (cadr v) (caddr v) el) e 0) pts)))
          ((and (= (car v) 42) (/= (cdr v) 0.0)) (setq ok nil))))
  (setq pts (reverse pts))
  (if (and pts (= 1 (logand 1 (cdr (assoc 70 ed))))) (setq pts (append pts (list (car pts)))))
  (setq v pts)
  (while (cdr v)
    (setq p (car v) q (cadr v) v (cdr v))
    (if (and (> (abs (- (car p) (car q))) 0.5) (> (abs (- (cadr p) (cadr q))) 0.5)) (setq ok nil)))
  (if ok
    (progn
      (foreach v ed (if (member (car v) '(8 6 48 62 370 420)) (setq base (cons v base))))
      (setq base (cons '(0 . "LINE") (reverse base))
            xd (assoc -3 (entget e (list *tkq-app*))))
      (while (cdr pts)
        (setq p (car pts) q (cadr pts) pts (cdr pts))
        (if (or (> (abs (- (car p) (car q))) 0.5) (> (abs (- (cadr p) (cadr q))) 0.5))
          (if (entmake (append base (list (cons 10 p) (cons 11 q)) (if xd (list xd))))
            (setq r (cons (entlast) r)))))
      (if r (entdel e))))
  r)

;; cao do cac net ngang dai (tong chieu dai >= lmin), tu tren xuong
(defun tkq:sp-ys (segs lmin / s y a it acc r)
  (foreach s segs
    (if (= (caddr s) "H")
      (progn
        (setq y (cadr (car s)) a nil)
        (foreach it acc (if (and (null a) (<= (abs (- (car it) y)) 1.0)) (setq a it)))
        (if a
          (setq acc (subst (cons (car a) (+ (cdr a) (- (caddr (car s)) (car (car s))))) a acc))
          (setq acc (cons (cons y (- (caddr (car s)) (car (car s)))) acc))))))
  (foreach it acc (if (>= (cdr it) lmin) (setq r (cons (car it) r))))
  (vl-sort r '>))

;; them e vao bang thu k (bien out cua tkq:sp-table)
(defun tkq:sp-add (k e / a)
  (setq a (assoc k out) out (subst (cons k (cons e (cdr a))) a out)))

;; doi tuong thuoc tieu de: giu o bang dau, chep sang cac bang sau
(defun tkq:sp-head (e / pt cp)
  (foreach pt parts
    (if (= (car pt) 0)
      (tkq:sp-add 0 e)
      (progn
        (setq cp (tkq:sp-copy e))
        (tkq:move cp (cadddr pt) 0.0)
        (tkq:sp-add (car pt) cp)))))

;; bang chua cao do y (phan du lieu). Moi phan tu parts = (k y-tren y-duoi dx dy)
(defun tkq:sp-at (y / pt r)
  (foreach pt parts
    (if (and (null r) (> y (caddr pt))) (setq r pt)))
  (if r r (last parts)))

;; 1 bang (hop ds-doi-tuong) -> ds bang sau khi tach ; khong can tach -> (list c)
(defun tkq:sp-table (c maxr / b w e ed ty bb cy top segs ys y hdr n np k pt parts out bot rh s
                       col0 gys texts ents p q x lo hi o1 o2 hit pcs first cp gt gb g cnt lab a z objs h wf res)
  (setq b (car c) w (- (caddr b) (car b)))
  (foreach e (cadr c)
    (if (and (tkq:gx-istk e) (setq bb (tkq:bb e)))
      (progn
        (setq cy (cadr (tkq:gx-mid bb)))
        (if (or (null top) (> cy top)) (setq top cy))))
    (foreach s (tkq:gx-esegs e) (setq segs (cons s segs))))
  ;; hdr = net ngang ngay tren dong TK_n dau tien = day phan tieu de cot
  (if top
    (progn
      (setq ys (tkq:sp-ys segs (* 0.5 w)))
      (foreach y ys (if (> y top) (setq hdr y)))))
  (if hdr
    (progn
      (foreach y ys (if (<= y (+ hdr 0.5)) (setq res (cons y res))))
      (setq ys (reverse res) res nil n (1- (length ys)))))
  (if (or (null hdr) (<= n maxr))
    (list c)
    (progn
      (setq np (/ (+ n maxr -1) maxr) bot (nth n ys) rh (/ (- hdr bot) n) k 0)
      (repeat np
        (setq y (nth (* k maxr) ys)
              parts (append parts (list (list k y (nth (min n (* (1+ k) maxr)) ys) (* k 1.15 w) (- hdr y))))
              out (append out (list (list k)))
              k (1+ k)))
      ;; mep phai cot dau (cot ten cau kien) va cac net ngang suot bang (ranh gioi cau kien)
      (foreach s segs
        (if (and (= (caddr s) "V") (> (car (car s)) (+ (car b) 1.0))
                 (or (null col0) (< (car (car s)) col0)))
          (setq col0 (car (car s))))
        (if (and (= (caddr s) "H") (<= (car (car s)) (+ (car b) 1.0))
                 (< (cadr (car s)) (- hdr 1.0)) (> (cadr (car s)) (+ bot 1.0)))
          (setq gys (cons (cadr (car s)) gys))))
      (setq gys (cons hdr (cons bot gys)))
      ;; PLINE lon (vien / net ke) -> LINE
      (foreach e (cadr c)
        (setq res nil)
        (if (and (= (cdr (assoc 0 (entget e))) "LWPOLYLINE")
                 (setq bb (tkq:bb e))
                 (< (cadr bb) (+ hdr 0.5))
                 (or (>= (- (caddr bb) (car bb)) (* 0.5 w)) (>= (- (cadddr bb) (cadr bb)) (* 1.5 rh))))
          (setq res (tkq:sp-explode e)))
        (if res (setq ents (append res ents)) (setq ents (cons e ents))))
      ;; chu trong cot dau
      (if col0
        (foreach e ents
          (if (and (member (cdr (assoc 0 (entget e))) '("TEXT" "MTEXT")) (setq bb (tkq:bb e)))
            (progn
              (setq p (tkq:gx-mid bb))
              (if (and (< (car p) col0) (< (cadr p) hdr)) (setq texts (cons (cadr p) texts)))))))
      ;; net day bang -> chep lam net day cho cac bang truoc bang cuoi
      (foreach e ents
        (setq ed (entget e))
        (if (= (cdr (assoc 0 ed)) "LINE")
          (progn
            (setq p (cdr (assoc 10 ed)) q (cdr (assoc 11 ed)))
            (if (and (<= (abs (- (cadr p) (cadr q))) 0.5) (<= (abs (- (cadr p) bot)) 1.0))
              (foreach pt parts
                (if (< (car pt) (1- np))
                  (progn
                    (setq cp (tkq:sp-copy e) y (+ (caddr pt) (nth 4 pt)))
                    (tkq:sp-line cp (+ (car p) (cadddr pt)) y (+ (car q) (cadddr pt)) y)
                    (tkq:sp-add (car pt) cp))))))))
      (foreach e ents
        (setq ed (entget e) ty (cdr (assoc 0 ed)) p (cdr (assoc 10 ed)) q (cdr (assoc 11 ed)))
        (cond
          ;; net ngang
          ((and (= ty "LINE") (<= (abs (- (cadr p) (cadr q))) 0.5))
           (setq y (cadr p))
           (cond
             ((>= y (- hdr 1.0)) (tkq:sp-head e))
             (T
              (setq hit nil)
              (foreach pt parts
                (if (and (> (car pt) 0) (<= (abs (- y (cadr pt))) 1.0)) (setq hit T)))
              (if hit
                (entdel e)
                (progn
                  (setq pt (if (<= (abs (- y bot)) 1.0) (last parts) (tkq:sp-at y)))
                  (tkq:move e (cadddr pt) (nth 4 pt))
                  (tkq:sp-add (car pt) e))))))
          ;; net doc: cat theo tung bang, phan tieu de lap lai
          ((and (= ty "LINE") (<= (abs (- (car p) (car q))) 0.5))
           (setq x (car p) lo (min (cadr p) (cadr q)) hi (max (cadr p) (cadr q)) pcs nil)
           (if (>= lo (- hdr 1.0))
             (tkq:sp-head e)
             (progn
               (foreach pt parts
                 (setq o1 (min hi (cadr pt)) o2 (max lo (caddr pt)) hit (> (- o1 o2) 1.0))
                 (cond
                   ((> hi (+ hdr 1.0))
                    (setq pcs (cons (list pt hi (if hit (+ o2 (nth 4 pt)) hdr)) pcs)))
                   (hit (setq pcs (cons (list pt (+ o1 (nth 4 pt)) (+ o2 (nth 4 pt))) pcs)))))
               (if pcs
                 (progn
                   (setq objs (list e))
                   (repeat (1- (length pcs)) (setq objs (cons (tkq:sp-copy e) objs)))
                   (foreach g pcs
                     (setq pt (car g) cp (car objs) objs (cdr objs))
                     (tkq:sp-line cp (+ x (cadddr pt)) (cadr g) (+ x (cadddr pt)) (caddr g))
                     (tkq:sp-add (car pt) cp)))
                 (tkq:sp-add 0 e)))))
          ;; doi tuong khac (block TK_n, chu ...)
          (T
           (setq bb (tkq:bb e))
           (setq a (if bb (tkq:gx-mid bb) (trans p e 0)) cy (cadr a))
           (cond
             ((> cy hdr) (tkq:sp-head e))
             (T
              ;; ten cau kien: chu o cot dau, chu dung hoac it chu trong 1 doan dai
              (setq lab nil pcs nil)
              (if (and col0 (member ty '("TEXT" "MTEXT")) (< (car a) col0))
                (progn
                  (setq gt nil gb nil cnt 0)
                  (foreach y gys
                    (if (and (> y cy) (or (null gt) (< y gt))) (setq gt y))
                    (if (and (<= y cy) (or (null gb) (> y gb))) (setq gb y)))
                  (if (and gt gb)
                    (progn
                      (foreach y texts (if (and (> y gb) (< y gt)) (setq cnt (1+ cnt))))
                      (setq lab (or (> (abs (sin (cond ((cdr (assoc 50 ed))) (T 0.0)))) 0.7)
                                    (and (<= cnt 3) (> (- gt gb) (* 3.5 rh)))))
                      (if lab
                        (foreach pt parts
                          (setq o1 (min gt (cadr pt)) o2 (max gb (caddr pt)))
                          (if (> (- o1 o2) 1.0) (setq pcs (cons (list pt o1 o2) pcs)))))))))
              (if (cdr pcs)
                (progn
                  (setq objs (list e) h (- (cadddr bb) (cadr bb)))
                  (repeat (1- (length pcs)) (setq objs (cons (tkq:sp-copy e) objs)))
                  (foreach g pcs
                    (setq pt (car g) cp (car objs) objs (cdr objs) o1 (cadr g) o2 (caddr g))
                    (tkq:move cp (cadddr pt) (+ (nth 4 pt) (- (/ (+ o1 o2) 2.0) cy)))
                    ;; doan con qua ngan -> thu hep chu
                    (if (and (= ty "TEXT") (> h (* 0.95 (- o1 o2)))
                             (> (abs (sin (cond ((cdr (assoc 50 ed))) (T 0.0)))) 0.7))
                      (progn
                        (setq wf (max 0.4 (* (cond ((cdr (assoc 41 ed))) (T 1.0)) (/ (* 0.95 (- o1 o2)) h)))
                              z (entget cp))
                        (if (assoc 41 z) (entmod (subst (cons 41 wf) (assoc 41 z) z)))))
                    (tkq:sp-add (car pt) cp)))
                (progn
                  (setq pt (tkq:sp-at cy))
                  (tkq:move e (cadddr pt) (nth 4 pt))
                  (tkq:sp-add (car pt) e))))))))
      (foreach pt parts
        (setq res (append res (list (list (list (+ (car b) (cadddr pt)) (+ (caddr pt) (nth 4 pt))
                                                (+ (caddr b) (cadddr pt)) (cadddr b))
                                          (cdr (assoc (car pt) out)))))))
      (princ (strcat "\nTach bang " (itoa n) " dong -> " (itoa np) " bang (toi da " (itoa maxr) " dong / bang)."))
      res)))

(defun tkq:sp-all (tbs / c r)
  (if (and (= *tkq-split* 1) (> *tkq-maxr* 0))
    (progn
      (foreach c tbs (setq r (append r (tkq:sp-table c *tkq-maxr*))))
      r)
    tbs))

(defun c:TKGHEPKHUNG ( / ss xs tbs gx fe dfl try r ed sc)
  (setq *tk-old-err* *error* *error* tk:err)
  (setq sc (/ *tkq-tl* 50.0))
  (princ "\nQuet chon cac bang thong ke thep co block TK_1...TK_9 (Enter = tat ca): ")
  (setq ss (ssget))
  (setq xs (if ss ss (ssget "_X" (list (cons 410 (tkq:gx-space)) '(-3 ("TKQ_TBL"))))))
  (setq tbs (if xs (tkq:tbls xs sc)))
  (if (setq gx (tkq:gx-tables ss tbs))
    (setq tbs (tkq:tsort (append tbs gx) sc)))
  (if (null tbs)
    (princ "\nKhong tim thay bang thong ke nao co block TK_1...TK_9 (bang can co net ke ngang / doc bang LINE hoac PLINE).")
    (progn
      (princ (strcat "\nNhan dang duoc " (itoa (length tbs)) " bang thong ke."))
      (princ (strcat "\nThu tu ghep: "
                     (if (= *tkq-gord* 2) "ngang truoc (het hang roi xuong hang ke)" "doc truoc (het cot roi sang cot ke)")
                     ", ngang " (if (= *tkq-gxdir* 2) "Phai->Trai" "Trai->Phai")
                     ", doc " (if (= *tkq-gydir* 2) "Duoi->Tren" "Tren->Duoi")
                     " (doi trong setup TKSANTHANG)."))
      ;; chon khung: Enter = khung mac dinh ; ERRNO 7 = bam truot thi hoi lai
      (setq try 0)
      (while (and (not fe) (not dfl) (< try 3))
        (vl-catch-all-apply 'setvar (list "ERRNO" 0))
        (setq r (entsel "\nChon khung ban ve (block khung) <Enter = khung mac dinh>: "))
        (cond
          (r (setq fe (car r)))
          ((= (getvar "ERRNO") 7)
           (setq try (1+ try))
           (princ "\nBam truot - chon lai, hoac Enter de dung khung mac dinh."))
          (T (setq dfl T))))
      (if fe (setq ed (entget fe)))
      (cond
        ((and (not fe) (not dfl)) (princ "\nChua chon khung -> huy."))
        ((and dfl (not (tkq:df-import)))
         (princ (strcat "\nKhong lay duoc block " *tkq-dfblk* " (can file Form_cad.dwg canh lisp) -> huy.")))
        ((and fe (= (cdr (assoc 0 ed)) "INSERT") (not (equal (cond ((cdr (assoc 50 ed))) (1 0.0)) 0.0 0.001)))
         (princ "\nKhung dang bi xoay -> xoay ve 0 do roi chay lai."))
        (T (tkq:ghep tbs fe dfl sc)))))
  (setq *error* *tk-old-err*)
  (princ)
)

(defun tkq:ghep (tbs fe dfl sc / rc fbb Wf Hs Xr ten pb inplace dx0 dy0 ox oy X0 Ytop W gap k pr tw xcur ytb g e
                     ob cp so0 sw nsh a en te tcp cur isdf deftxt made picked kw bx by)
  (if fe (setq rc (tkq:khung-rc fe)))
  (setq isdf (or dfl (tkq:isdfblk fe)))
  (if (or dfl rc)
    (progn
      ;; chu ten ban ve
      (setq te (tkq:pick-text
                 (if isdf
                   "\nChon text ten ban ve (Enter = mac dinh THONG KE THEP): "
                   "\nChon text ten ban ve (Enter = dung thuoc tinh TEN cua khung): ")))
      (initget "Ngang Doc")
      (setq kw (getkword (strcat "\nSap khung theo phuong [Ngang/Doc] <" *tkq-kdir* ">: ")))
      (if kw (setq *tkq-kdir* kw))
      (setq pb (getpoint (if dfl
                           "\nGoc duoi-trai khung dau tien (Enter = dat ben phai cac bang): "
                           "\nGoc duoi-trai khung dau tien (Enter = dung ngay khung da chon): ")))
      (if pb (setq pb (trans pb 1 0)))
      (if dfl
        (progn
          ;; text da chon chi dung de lay noi dung ten
          (if te (setq picked (tkq:txtval te) te nil))
          (if (null pb)
            (progn
              (foreach e tbs
                (setq bx (if bx (max bx (caddr (car e))) (caddr (car e)))
                      by (if by (min by (cadr (car e))) (cadr (car e)))))
              (setq pb (list (+ bx (* 2000.0 sc)) by 0.0))))
          (setq fe (tkq:df-frame pb sc) pb nil)
          (setq rc (tkq:khung-rc fe))
          (princ (strcat "\nDung khung mac dinh " *tkq-dfblk* ", ti le 1/" (rtos *tkq-tl* 2 0) "."))))))
  (if (and fe rc (setq fbb (tkq:bb fe)))
    (progn
      (setq Wf (- (caddr fbb) (car fbb)) Hs (- (cadddr fbb) (cadr fbb)))
      (setq Xr (tkq:right fe rc))
      (princ (strcat "\nVung ve: rong " (rtos (- Xr (car rc)) 2 0) " x cao " (rtos (- (cadddr rc) (cadr rc)) 2 0)))
      ;; TEN BAN VE
      (cond
        ;; khung mac dinh: chu co san trong o ten, chua co thi tao "THONG KE THEP"
        ((and isdf (not te) (or dfl picked (not (tkq:df-hasten fe))))
         (if (not (setq te (tkq:df-ttlfind fe))) (setq te (tkq:df-ttlnew fe) made te))
         (setq cur (if te (tkq:txtval te) ""))
         (setq ten (cond (picked)
                         ((or (= (vl-string-trim " " cur) "") (tkq:df-isttl cur)) *tkq-dfttl*)
                         (T cur))
               deftxt T))
        (te
         (setq cur (tkq:txtval te))
         (setq ten (getstring T (strcat "\nTen ban ve <" cur ">: ")))
         (if (= ten "") (setq ten cur)))
        ((assoc "TEN" (tk:atts fe))
         (setq cur (tk:nz (tk:attval (tk:atts fe) "TEN") ""))
         (setq ten (getstring T (strcat "\nTen ban ve <" cur ">: ")))
         (if (= ten "") (setq ten cur)))
        (T (princ "\nKhung khong co thuoc tinh TEN va khong chon text -> bo qua ghi ten ban ve.")))
      (setq inplace (not pb) dx0 0.0 dy0 0.0)
      (if pb (setq dx0 (- (car pb) (car fbb)) dy0 (- (cadr pb) (cadr fbb))))
      (setq X0 (+ (car rc) dx0) Ytop (+ (cadddr rc) dy0) W (- Xr (car rc)))
      ;; so hieu SO cua khung goc (de tang cho cac to sau)
      (foreach a (tk:atts fe)
        (if (= (car a) "SO") (setq so0 (cdr (assoc 1 (entget (cdr a)))))))
      ;; tach bang qua so dong toi da roi xep 2 bang / khung
      (setq tbs (tkq:sp-all tbs))
      (if (vl-some '(lambda (a) (> (+ (- (cadddr (car a)) (cadr (car a))) (* 600.0 sc))
                                   (- (cadddr rc) (cadr rc))))
                   tbs)
        (princ "\nCanh bao: bang cao hon vung ve - bat Tu dong tach bang / giam So dong toi da trong setup TKSANTHANG."))
      (setq nsh 0 g tbs)
      (while g
        (setq ox (if (= *tkq-kdir* "Doc") 0.0 (* nsh Wf))
              oy (if (= *tkq-kdir* "Doc") (- (* nsh Hs)) 0.0))
        (setq pr (list (car g)) g (cdr g))
        (if g (setq pr (append pr (list (car g))) g (cdr g)))
        (setq sw 0.0)
        (foreach e pr (setq sw (+ sw (- (caddr (car e)) (car (car e))))))
        (setq gap (* 1000.0 sc))
        (if (> (+ sw (* gap (1- (length pr)))) W)
          (setq gap (max 100.0 (/ (- W sw) (max 1 (1- (length pr)))))))
        (if (> sw W) (princ "\nCanh bao: bang thong ke rong hon vung ve - kiem tra khung/ti le."))
        (setq tw (+ sw (* gap (1- (length pr)))))
        (setq xcur (+ X0 ox (max 0.0 (/ (- W tw) 2.0)))
              ytb (- (+ Ytop oy) (* 600.0 sc)))
        (foreach e pr
          (foreach en (cadr e) (tkq:move en (- xcur (car (car e))) (- ytb (cadddr (car e)))))
          (setq xcur (+ xcur (- (caddr (car e)) (car (car e))) gap)))
        ;; khung cho to nay (thuoc tinh TEN chi ghi khi KHONG co text ten)
        (setq ob (vlax-ename->vla-object fe))
        (if (and inplace (= nsh 0))
          (progn
            (tkq:frame-att ob (if te nil ten) 0 so0)
            (if te
              (if deftxt (tkq:df-settxt te ten) (tkq:put-text (vlax-ename->vla-object te) ten))))
          (progn
            (setq cp (vla-copy ob))
            (vla-move cp (vlax-3d-point 0.0 0.0 0.0) (vlax-3d-point (+ dx0 ox) (+ dy0 oy) 0.0))
            (tkq:frame-att cp (if te nil ten) nsh so0)
            ;; text ten ban ve: copy cung khung roi ghi ten
            (if te
              (progn
                (setq tcp (vla-copy (vlax-ename->vla-object te)))
                (vla-move tcp (vlax-3d-point 0.0 0.0 0.0) (vlax-3d-point (+ dx0 ox) (+ dy0 oy) 0.0))
                (if deftxt (tkq:df-settxt (vlax-vla-object->ename tcp) ten) (tkq:put-text tcp ten))))))
        (setq nsh (1+ nsh)))
      ;; co chon diem rieng: khung goc giu nguyen -> bo chu mac dinh vua them vao khung goc
      (if (and made pb (entget made)) (entdel made))
      (princ (strcat "\nTKGHEPKHUNG xong: " (itoa (length tbs)) " bang -> " (itoa nsh) " khung (phuong " *tkq-kdir* ").")))
    (princ "\nKhong xac dinh duoc khung ban ve.")))



;;; ===========================================================================
;;; GIAO DIEN: chu tieng Viet co dau, bang lenh tat, huong dan su dung
;;;   Chuoi tieng Viet luu dang \\U+XXXX (file van la ASCII). Khi hien thi:
;;;   CAD ho tro Unicode -> co dau ; khong ho tro -> tu bo dau, khong bi loi font.
;;;   TKDAU : bat / tat chu co dau trong hop thoai (neu may hien thi sai)
;;; ===========================================================================
(setq *tkq-uni* nil *tkq-skip* nil *tkq-hlp-i* 0)

(defun tkq:reg-read (nm / r)
  (setq r (vl-catch-all-apply 'vl-registry-read (list "HKEY_CURRENT_USER\\Software\\TKTHEP" nm)))
  (if (= (type r) 'STR) r)
)

(defun tkq:reg-write (nm v)
  (vl-catch-all-apply 'vl-registry-write (list "HKEY_CURRENT_USER\\Software\\TKTHEP" nm v))
)

(defun tkq:tmp (nm / d)
  (setq d (getvar "TEMPPREFIX"))
  (strcat d (if (wcmatch d "*[/\\\\]") "" "\\") nm)
)

;; T = chuoi LISP giu duoc Unicode, ghi duoc file UTF-8 va CAD doc duoc DCL UTF-8
(defun tkq:uni-p ( / r)
  (if (null *tkq-uni*)
    (progn
      (setq *tkq-uni* 0)
      (if (/= (tkq:reg-read "NoAccent") "1")
        (progn
          (setq r (vl-catch-all-apply 'tkq:uni-test nil))
          (if (and (not (vl-catch-all-error-p r)) r) (setq *tkq-uni* 1))))))
  (= *tkq-uni* 1)
)

(defun tkq:uni-test ( / ch f fn id ok)
  (setq ch (chr 7879))
  (if (and (= (strlen ch) 1) (= (ascii ch) 7879))
    (progn
      (setq fn (tkq:tmp "tkq_test.txt")
            f (vl-catch-all-apply 'open (list fn "w" "utf8-bom")))
      (if (and f (not (vl-catch-all-error-p f)))
        (progn
          (write-line ch f)
          (close f)
          (setq ok (>= (vl-file-size fn) 6))
          (vl-file-delete fn)))
      (if ok
        (progn
          (setq fn (tkq:tmp "tkq_test.dcl") f (open fn "w" "utf8-bom"))
          (write-line (strcat "tkq_t : dialog { label = \"" ch "\"; ok_only; }") f)
          (close f)
          (setq id (load_dialog fn) ok (> id 0))
          (if ok (unload_dialog id))
          (vl-file-delete fn)))))
  ok
)

(defun tkq:hex (s / n c i)
  (setq n 0 i 1 s (strcase s))
  (repeat (strlen s)
    (setq c (ascii (substr s i 1))
          n (+ (* n 16) (if (> c 57) (- c 55) (- c 48)))
          i (1+ i)))
  n
)

;; ma Unicode tieng Viet -> chu khong dau
(defun tkq:plain (c / u b r)
  (cond
    ((= c 272) "D")
    ((= c 273) "d")
    ((and (>= c 7840) (<= c 7929))
     (setq b (cond ((<= c 7863) "A") ((<= c 7879) "E") ((<= c 7883) "I")
                   ((<= c 7907) "O") ((<= c 7921) "U") (T "Y")))
     (if (= (rem c 2) 0) b (strcase b T)))
    (T
     (foreach u '((192 195 "A") (200 202 "E") (204 205 "I") (210 213 "O") (217 218 "U") (221 221 "Y")
                  (224 227 "a") (232 234 "e") (236 237 "i") (242 245 "o") (249 250 "u") (253 253 "y")
                  (258 258 "A") (259 259 "a") (296 296 "I") (297 297 "i") (360 360 "U") (361 361 "u")
                  (416 416 "O") (417 417 "o") (431 431 "U") (432 432 "u"))
       (if (and (>= c (car u)) (<= c (cadr u))) (setq r (caddr u))))
     (if r r "?"))
  )
)

;; doi \\U+XXXX trong chuoi thanh ky tu co dau (hoac chu khong dau)
(defun tkq:u (s / p r c)
  (setq r "")
  (while (setq p (vl-string-search "\\U+" s))
    (setq c (tkq:hex (substr s (+ p 4) 4))
          r (strcat r (substr s 1 p) (if (tkq:uni-p) (chr c) (tkq:plain c)))
          s (substr s (+ p 8))))
  (strcat r s)
)

(defun tkq:st (key val) (set_tile key (tkq:u val)))
(defun tkq:fopen (fn) (if (tkq:uni-p) (open fn "w" "utf8-bom") (open fn "w")))
(defun tkq:wl (s f) (write-line (tkq:u s) f))

(defun c:TKDAU ( / on)
  (setq on (= (tkq:reg-read "NoAccent") "1"))
  (tkq:reg-write "NoAccent" (if on "0" "1"))
  (setq *tkq-uni* nil)
  (cond
    ((not on) (princ "\nHop thoai TKTHEP: TAT chu co dau."))
    ((tkq:uni-p) (princ "\nHop thoai TKTHEP: BAT chu co dau."))
    (T (princ "\nCAD nay chua hien duoc chu co dau (AutoCAD 2021 tro len: dat LISPSYS = 1 roi khoi dong lai CAD).")))
  (princ)
)

;; ---------------------------------------------------------------------------
;; LENH TAT : (lenh-goc  lenh-tat-mac-dinh  mo-ta)
;; ---------------------------------------------------------------------------
(setq *tkq-al-items*
  '(("TKSANTHANG" "TKQ" "Th\\U+00E9p s\\U+00E0n: qu\\U+00E9t m\\U+1EB7t b\\U+1EB1ng ra b\\U+1EA3ng th\\U+1ED1ng k\\U+00EA")
    ("TKGHEPKHUNG" "GKTK" "Gh\\U+00E9p b\\U+1EA3ng th\\U+1ED1ng k\\U+00EA (block TK_n) v\\U+00E0o khung")
    ("GTTTHANG" "" "Th\\U+00E9p s\\U+00E0n: g\\U+1ECDi thanh th\\U+00E9p TK_n")
    ("GBTKTHANG" "" "Th\\U+00E9p s\\U+00E0n: g\\U+1ECDi b\\U+1EA3ng th\\U+1ED1ng k\\U+00EA tr\\U+1ED1ng")
    ("TKS" "3" "Th\\U+00E9p s\\U+00E0n: s\\U+1EEDa / \\U+0111\\U+1ED5i lo\\U+1EA1i block th\\U+1ED1ng k\\U+00EA")
    ("TTK" "" "Th\\U+00E9p s\\U+00E0n: t\\U+1ED5ng h\\U+1EE3p theo \\U+0111\\U+01B0\\U+1EDDng k\\U+00EDnh")
    ("CDNT" "" "Th\\U+00E9p s\\U+00E0n: chi\\U+1EC1u d\\U+00E0i n\\U+1ED1i th\\U+00E9p")
    ("TKLAYER" "TKLS" "Th\\U+00E9p s\\U+00E0n: ch\\U+1ECDn layer, text style")
    ("TKDYN" "" "Th\\U+00E9p s\\U+00E0n: xem thu\\U+1ED9c t\\U+00EDnh block r\\U+1EA3i th\\U+00E9p")
    ("TKQCK" "TKCK" "Qu\\U+00E9t c\\U+1EA5u ki\\U+1EC7n \\U+0111\\U+00E3 v\\U+1EBD -> b\\U+1EA3ng th\\U+1ED1ng k\\U+00EA")
    ("TKLENH" "" "Th\\U+00E9p s\\U+00E0n: m\\U+1EDF b\\U+1EA3ng l\\U+1EC7nh t\\U+1EAFt")
    ("TKHELP" "" "Th\\U+00E9p s\\U+00E0n: h\\U+01B0\\U+1EDBng d\\U+1EABn s\\U+1EED d\\U+1EE5ng")))

(defun tkq:al-defaults ()
  (mapcar '(lambda (x) (cons (car x) (cadr x))) *tkq-al-items*)
)

(defun tkq:al-get (cmd) (cdr (assoc cmd *tkq-al*)))

;; doc lenh tat da luu: registry truoc, sau do phien hien tai (vl-bb)
(defun tkq:al-load ( / v it p k)
  (setq *tkq-al* (tkq:al-defaults))
  (setq v (tkq:reg-read "Alias"))
  (if (null v) (setq v (vl-catch-all-apply 'vl-bb-ref (list 'TKQ_ALIAS))))
  (if (= (type v) 'STR)
    (foreach it (tkq:split v)
      (if (setq p (vl-string-search "=" it))
        (progn
          (setq k (substr it 1 p))
          (if (assoc k *tkq-al*)
            (setq *tkq-al* (subst (cons k (substr it (+ p 2))) (assoc k *tkq-al*) *tkq-al*)))))))
)

(defun tkq:al-save ( / s x)
  (setq s "V1")
  (foreach x *tkq-al* (setq s (strcat s "|" (car x) "=" (cdr x))))
  (vl-catch-all-apply 'vl-bb-set (list 'TKQ_ALIAS s))
  (tkq:reg-write "Alias" s)
)

;; go cac lenh tat cu cua lisp nay roi dinh nghia lai theo bang hien tai
(defun tkq:al-apply ( / a x)
  (foreach a *tkq-al-on* (set (read (strcat "c:" a)) nil))
  (setq *tkq-al-on* nil)
  (foreach x *tkq-al*
    (if (/= (cdr x) "")
      (progn
        (eval (list 'defun (read (strcat "c:" (cdr x))) '()
                    (list (read (strcat "c:" (car x))))))
        (setq *tkq-al-on* (cons (cdr x) *tkq-al-on*)))))
)

;; kiem tra lenh tat a cho lenh goc cmd: tra ve cau bao loi hoac nil
(defun tkq:al-check (cmd a / r)
  (cond
    ((= a "") nil)
    ((or (> (strlen a) 20)
         (not (vl-every '(lambda (c) (or (and (>= c 65) (<= c 90)) (and (>= c 48) (<= c 57)) (= c 95) (= c 45)))
                        (vl-string->list a))))
     "Ch\\U+1EC9 d\\U+00F9ng ch\\U+1EEF kh\\U+00F4ng d\\U+1EA5u, s\\U+1ED1, d\\U+1EA5u - ho\\U+1EB7c _ (t\\U+1ED1i \\U+0111a 20 k\\U+00FD t\\U+1EF1, kh\\U+00F4ng c\\U+00F3 kho\\U+1EA3ng tr\\U+1EAFng).")
    ((assoc a *tkq-al*) (strcat a " tr\\U+00F9ng t\\U+00EAn m\\U+1ED9t l\\U+1EC7nh g\\U+1ED1c."))
    ((vl-some '(lambda (x) (and (/= (car x) cmd) (= (cdr x) a))) *tkq-al*)
     (strcat a " \\U+0111\\U+00E3 d\\U+00F9ng cho l\\U+1EC7nh kh\\U+00E1c trong b\\U+1EA3ng."))
    ((progn (setq r (vl-catch-all-apply 'getcname (list a))) (= (type r) 'STR))
     (strcat a " tr\\U+00F9ng l\\U+1EC7nh c\\U+1EE7a CAD."))
    ((and (not (member a *tkq-al-on*)) (eval (read (strcat "c:" a))))
     (strcat a " \\U+0111\\U+00E3 \\U+0111\\U+01B0\\U+1EE3c lisp kh\\U+00E1c s\\U+1EED d\\U+1EE5ng."))
  )
)

;; sua 1 o lenh tat: hop le thi ap dung + luu ngay ; sai thi tra lai gia tri cu
(defun tkq:al-edit (i / cmd key a old bad)
  (setq cmd (car (nth i *tkq-al-items*)) key (strcat "a_" (itoa i))
        old (tkq:al-get cmd)
        a (strcase (vl-string-trim " " (get_tile key))))
  (cond
    ((= a old) (set_tile key old) T)
    ((setq bad (tkq:al-check cmd a))
     (set_tile key old)
     (tkq:st "error" bad)
     nil)
    (T
     (setq *tkq-al* (subst (cons cmd a) (assoc cmd *tkq-al*) *tkq-al*))
     (tkq:al-apply)
     (tkq:al-save)
     (set_tile key a)
     (tkq:st "error" (if (= a "")
                       (strcat "\\U+0110\\U+00E3 l\\U+01B0u: b\\U+1ECF l\\U+1EC7nh t\\U+1EAFt c\\U+1EE7a " cmd ".")
                       (strcat "\\U+0110\\U+00E3 l\\U+01B0u: " a " = " cmd ".")))
     T)
  )
)

;; ghi het cac o con dang sua truoc khi roi bang ; T = khong co loi
(defun tkq:al-commit ( / i ok)
  (setq i 0 ok T)
  (repeat (length *tkq-al-items*)
    (if (not (tkq:al-edit i)) (setq ok nil))
    (setq i (1+ i)))
  ok
)

(defun tkq:al-fill ( / i x)
  (setq i 0)
  (foreach x *tkq-al-items*
    (set_tile (strcat "a_" (itoa i)) (tkq:al-get (car x)))
    (setq i (1+ i)))
)

(defun tkq:al-reset ()
  (setq *tkq-al* (tkq:al-defaults))
  (tkq:al-apply)
  (tkq:al-save)
  (tkq:al-fill)
  (tkq:st "error" "\\U+0110\\U+00E3 \\U+0111\\U+01B0a l\\U+1EC7nh t\\U+1EAFt v\\U+1EC1 m\\U+1EB7c \\U+0111\\U+1ECBnh v\\U+00E0 l\\U+01B0u.")
)

(defun tkq:al-init ( / i)
  (tkq:al-fill)
  (tkq:st "error" "")
  (setq i 0)
  (repeat (length *tkq-al-items*)
    (action_tile (strcat "a_" (itoa i)) (strcat "(tkq:al-edit " (itoa i) ")"))
    (setq i (1+ i)))
  (action_tile "reset" "(tkq:al-reset)")
  (action_tile "accept" "(if (tkq:al-commit) (done_dialog 1))")
)

(defun tkq:cmd-dcl (tabs / r i x)
  (setq i 0)
  (foreach x *tkq-al-items*
    (setq r (append r (list
              (strcat "    : row { : text { label = \"" (car x) "\"; width = 16; fixed_width = true; }"
                      " : edit_box { key = \"a_" (itoa i) "\"; edit_width = 14; fixed_width = true; }"
                      " : text { label = \"" (caddr x) "\"; width = 50; } }")))
          i (1+ i)))
  (append
    (list "tkq_cmd : dialog {" "  label = \"TKTHEP - L\\U+1EC7nh t\\U+1EAFt\";")
    tabs
    (list "  : boxed_column {"
          "    label = \"Th\\U+00E9p s\\U+00E0n:  L\\U+1EC7nh g\\U+1ED1c  |  L\\U+1EC7nh t\\U+1EAFt  |  Ch\\U+1EE9c n\\U+0103ng\";")
    r
    (list "  }"
          "  : text { label = \"G\\U+00F5 l\\U+1EC7nh t\\U+1EAFt r\\U+1ED3i Enter ho\\U+1EB7c b\\U+1EA5m ra ngo\\U+00E0i \\U+00F4: t\\U+1EF1 l\\U+01B0u cho c\\U+00E1c l\\U+1EA7n m\\U+1EDF CAD sau. \\U+0110\\U+1EC3 tr\\U+1ED1ng = b\\U+1ECF l\\U+1EC7nh t\\U+1EAFt.\"; }"
          "  : row {"
          "    : button { key = \"reset\"; label = \"Reset m\\U+1EB7c \\U+0111\\U+1ECBnh\"; fixed_width = true; width = 20; }"
          "    : button { key = \"accept\"; label = \"Qu\\U+00E9t\"; fixed_width = true; width = 14; }"
          "    : button { key = \"cancel\"; label = \"\\U+0110\\U+00F3ng\"; is_cancel = true; fixed_width = true; width = 14; }"
          "  }"
          "  : text { key = \"error\"; width = 80; }"
          "}"))
)

;; ---------------------------------------------------------------------------
;; HUONG DAN SU DUNG : muc luc ben trai, noi dung ben phai ; (tieu-de dong ...)
;; ---------------------------------------------------------------------------
(setq *tkq-help*
  '(("1. Quy tr\\U+00ECnh nhanh"
     "B1. G\\U+00F5 APPLOAD, n\\U+1EA1p file lisp (n\\U+00EAn th\\U+00EAm v\\U+00E0o Startup Suite \\U+0111\\U+1EC3 t\\U+1EF1 n\\U+1EA1p)."
     "B2. R\\U+1EA3i th\\U+00E9p s\\U+00E0n b\\U+1EB1ng block \\U+0111\\U+1ED9ng c\\U+00F3 thu\\U+1ED9c t\\U+00EDnh DKT, KHT."
     "B3. G\\U+00F5 TKSANTHANG (TKQ), ch\\U+1EC9nh b\\U+1EA3ng Thi\\U+1EBFt l\\U+1EADp, b\\U+1EA5m Qu\\U+00E9t."
     "B4. Ch\\U+1ECDn block th\\U+00E9p t\\U+1EEBng m\\U+1EB7t b\\U+1EB1ng, Enter \\U+0111\\U+1EC3 k\\U+1EBFt th\\U+00FAc."
     "B5. Nh\\U+1EADp t\\U+00EAn c\\U+1EA5u ki\\U+1EC7n, s\\U+1ED1 l\\U+01B0\\U+1EE3ng, pick g\\U+00F3c tr\\U+00EAn-tr\\U+00E1i \\U+0111\\U+1EB7t b\\U+1EA3ng."
     "B6. G\\U+00F5 TKGHEPKHUNG (GKTK) \\U+0111\\U+1EC3 gh\\U+00E9p c\\U+00E1c b\\U+1EA3ng v\\U+00E0o khung b\\U+1EA3n v\\U+1EBD.")
    ("2. C\\U+00E0i \\U+0111\\U+1EB7t, block thi\\U+1EBFu"
     "- \\U+0110\\U+1EB7t file lisp v\\U+00E0 Form_cad.dxf (ho\\U+1EB7c .dwg) C\\U+00D9NG M\\U+1ED8T TH\\U+01AF M\\U+1EE4C."
     "- B\\U+1EA3n v\\U+1EBD ch\\U+01B0a c\\U+00F3 TK_2 / TK_4 / TK_5: lisp t\\U+1EF1 n\\U+1EA1p t\\U+1EEB Form_cad."
     "- Kh\\U+00F4ng th\\U+1EA5y file th\\U+00EC lisp h\\U+1ECFi ch\\U+1ECDn 1 l\\U+1EA7n v\\U+00E0 ghi nh\\U+1EDB th\\U+01B0 m\\U+1EE5c."
     "- Block th\\U+1ED1ng k\\U+00EA c\\U+1EA7n thu\\U+1ED9c t\\U+00EDnh: SH DK L1 L2 L3 DAI SL1 SLA DT TL."
     "  (TK_7 th\\U+00EAm L4, L5)")
    ("3. Nh\\U+1EADn d\\U+1EA1ng block r\\U+1EA3i th\\U+00E9p"
     "- Block \\U+0111\\U+1ED9ng c\\U+00F3 L1 L3 D1 D2 (L4 L5 n\\U+1EBFu c\\U+00F3) v\\U+00E0 thu\\U+1ED9c t\\U+00EDnh DKT."
     "- L4, L5 l\\U+00E0 chi\\U+1EC1u d\\U+00E0i m\\U+1ECF: l\\U+1EDBn h\\U+01A1n 0 l\\U+00E0 c\\U+00F3 m\\U+1ECF, b\\U+1EB1ng 0 l\\U+00E0 kh\\U+00F4ng m\\U+1ECF."
     "- Chi\\U+1EC1u d\\U+00E0i thanh = L1 + L3 + L4 + L5."
     "- Kh\\U+00F4ng m\\U+1ECF = TK_2, hai m\\U+1ECF = TK_4, m\\U+1ED9t m\\U+1ECF = TK_5."
     "- DKT \\U+0111\\U+1ECDc \\U+0111\\U+01B0\\U+1EE3c: %%c10a200, /g10a200, 2%%c10a200 (t\\U+01B0\\U+01A1ng \\U+0111\\U+01B0\\U+01A1ng a100)."
     "- Ki\\U+1EC3m tra 1 block: l\\U+1EC7nh TKDYN (ch\\U+1ECDn block r\\U+1EA3i th\\U+00E9p, kh\\U+00F4ng ch\\U+1ECDn TK_n).")
    ("4. B\\U+1EA3ng Thi\\U+1EBFt l\\U+1EADp"
     "- T\\U+1EC9 l\\U+1EC7 b\\U+1EA3n v\\U+1EBD, l\\U+00E0m tr\\U+00F2n chi\\U+1EC1u d\\U+00E0i, t\\U+1EC9 l\\U+1EC7 block TK_n trong b\\U+1EA3ng."
     "  Block TK_n to g\\U+1EA5p 10 l\\U+1EA7n th\\U+00EC nh\\U+1EADp 0.1."
     "- S\\U+1ED1 thanh = D/a + 1 (t\\U+00F9y ch\\U+1ECDn)."
     "- \\U+0110\\U+00E1nh l\\U+1EA1i s\\U+1ED1 hi\\U+1EC7u: b\\U+1ECF ch\\U+1ECDn th\\U+00EC gi\\U+1EEF t\\U+00EAn c\\U+0169, ch\\U+1EC9 \\U+0111\\U+1ED5i thanh tr\\U+00F9ng t\\U+00EAn."
     "- \\U+0110\\U+1EB7t t\\U+00EAn theo ph\\U+01B0\\U+01A1ng: ti\\U+1EC1n t\\U+1ED1 X (thanh ngang), Y (thanh d\\U+1ECDc)."
     "- S\\U+1ED1 th\\U+1EE9 t\\U+1EF1 b\\U+1EAFt \\U+0111\\U+1EA7u: t\\U+1EF1 nh\\U+1EDB s\\U+1ED1 cu\\U+1ED1i + 1 cho l\\U+1EA7n qu\\U+00E9t sau (s\\U+1EEDa \\U+0111\\U+01B0\\U+1EE3c)."
     "- Th\\U+1EE9 t\\U+1EF1 qu\\U+00E9t: h\\U+01B0\\U+1EDBng ngang, h\\U+01B0\\U+1EDBng d\\U+1ECDc v\\U+00E0 ph\\U+01B0\\U+01A1ng \\U+01B0u ti\\U+00EAn."
     "- Th\\U+00F4ng s\\U+1ED1 \\U+0111\\U+01B0\\U+1EE3c nh\\U+1EDB \\U+0111\\U+1EBFn khi t\\U+1EAFt CAD; m\\U+1EDF l\\U+1EA1i s\\U+1EBD v\\U+1EC1 m\\U+1EB7c \\U+0111\\U+1ECBnh.")
    ("5. Qu\\U+00E9t nhi\\U+1EC1u m\\U+1EB7t b\\U+1EB1ng"
     "- Ch\\U+1ECDn block l\\U+1EA7n l\\U+01B0\\U+1EE3t: m\\U+1EB7t b\\U+1EB1ng 1 = l\\U+1EDBp d\\U+01B0\\U+1EDBi (b\\U+1EA3n v\\U+1EBD \\U+1EDF tr\\U+00EAn)."
     "- Enter ngay l\\U+1EA7n \\U+0111\\U+1EA7u = qu\\U+00E9t t\\U+1EA5t c\\U+1EA3 nh\\U+01B0 1 m\\U+1EB7t b\\U+1EB1ng."
     "- Quy t\\U+1EAFc \\U+0111\\U+1EB7t t\\U+00EAn t\\U+00EDnh ri\\U+00EAng t\\U+1EEBng m\\U+1EB7t b\\U+1EB1ng, s\\U+1ED1 th\\U+1EE9 t\\U+1EF1 \\U+0111\\U+00E1nh ti\\U+1EBFp."
     "- Thanh gi\\U+1ED1ng nhau \\U+1EDF 2 m\\U+1EB7t b\\U+1EB1ng v\\U+1EABn l\\U+00E0 2 d\\U+00F2ng ri\\U+00EAng."
     "- Qu\\U+00E9t t\\U+1EEB 2 l\\U+1EA7n: h\\U+1ED9p tho\\U+1EA1i ghi t\\U+00EAn v\\U+00E0 s\\U+1ED1 l\\U+01B0\\U+1EE3ng cho t\\U+1EEBng l\\U+1EA7n qu\\U+00E9t."
     "- Ch\\U+1ECDn Chung 1 t\\U+00EAn n\\U+1EBFu ch\\U+1EC9 ghi m\\U+1ED9t t\\U+00EAn cho t\\U+1EA5t c\\U+1EA3.")
    ("6. B\\U+1EA3ng th\\U+1ED1ng k\\U+00EA, t\\U+00E1ch b\\U+1EA3ng"
     "- M\\U+1ED7i l\\U+1EA7n qu\\U+00E9t 1 b\\U+1EA3ng ri\\U+00EAng, ho\\U+1EB7c chung 1 b\\U+1EA3ng (ch\\U+1ECDn \\U+1EDF Thi\\U+1EBFt l\\U+1EADp)."
     "- T\\U+1EF1 t\\U+00E1ch b\\U+1EA3ng khi qu\\U+00E1 s\\U+1ED1 d\\U+00F2ng t\\U+1ED1i \\U+0111a; c\\U+00E1c b\\U+1EA3ng c\\U+00E1ch nhau 8650."
     "- GBTKTHANG: g\\U+1ECDi b\\U+1EA3ng th\\U+1ED1ng k\\U+00EA tr\\U+1ED1ng (t\\U+00EAn, t\\U+1EC9 l\\U+1EC7, s\\U+1ED1 d\\U+00F2ng)."
     "- GTTTHANG: g\\U+1ECDi thanh th\\U+00E9p TK_n; pick g\\U+00F3c tr\\U+00EAn-tr\\U+00E1i \\U+00F4 d\\U+1EEF li\\U+1EC7u \\U+0111\\U+1EA7u.")
    ("7. Gh\\U+00E9p khung b\\U+1EA3n v\\U+1EBD"
     "- G\\U+00F5 TKGHEPKHUNG (GKTK), qu\\U+00E9t b\\U+1EA3ng (Enter = t\\U+1EA5t c\\U+1EA3)."
     "- Gh\\U+00E9p \\U+0111\\U+01B0\\U+1EE3c m\\U+1ECDi b\\U+1EA3ng c\\U+00F3 block TK_1 ... TK_9 v\\U+00E0 n\\U+00E9t k\\U+1EBB (LINE / PLINE)."
     "- B\\U+1EA3ng qu\\U+00E1 s\\U+1ED1 d\\U+00F2ng t\\U+1ED1i \\U+0111a (Thi\\U+1EBFt l\\U+1EADp - T\\U+00E1ch b\\U+1EA3ng) \\U+0111\\U+01B0\\U+1EE3c t\\U+1EF1 t\\U+00E1ch, l\\U+1EB7p l\\U+1EA1i ti\\U+00EAu \\U+0111\\U+1EC1."
     "- Ch\\U+1ECDn khung; Enter = khung m\\U+1EB7c \\U+0111\\U+1ECBnh KHUNG LAM VIEC (l\\U+1EA5y t\\U+1EEB Form_cad.dwg)."
     "- Ch\\U+1ECDn text t\\U+00EAn b\\U+1EA3n v\\U+1EBD; Enter = thu\\U+1ED9c t\\U+00EDnh TEN c\\U+1EE7a khung."
     "- Khung m\\U+1EB7c \\U+0111\\U+1ECBnh + Enter: t\\U+00EAn b\\U+1EA3n v\\U+1EBD l\\U+00E0 TH\\U+1ED0NG K\\U+00CA TH\\U+00C9P."
     "- Ch\\U+1ECDn Ngang (sang ph\\U+1EA3i) ho\\U+1EB7c D\\U+1ECDc (xu\\U+1ED1ng d\\U+01B0\\U+1EDBi)."
     "- Ch\\U+1ECDn g\\U+00F3c d\\U+01B0\\U+1EDBi-tr\\U+00E1i khung \\U+0111\\U+1EA7u; Enter = khung \\U+0111\\U+00E3 ch\\U+1ECDn / b\\U+00EAn ph\\U+1EA3i c\\U+00E1c b\\U+1EA3ng."
     "- M\\U+1ED7i khung 2 b\\U+1EA3ng, t\\U+1EF1 copy khung cho c\\U+00E1c t\\U+1EDD ti\\U+1EBFp theo, t\\U+0103ng s\\U+1ED1 b\\U+1EA3n v\\U+1EBD."
     "- Th\\U+1EE9 t\\U+1EF1 gh\\U+00E9p b\\U+1EA3ng ch\\U+1ECDn \\U+1EDF tab Thi\\U+1EBFt l\\U+1EADp (m\\U+1EB7c \\U+0111\\U+1ECBnh tr\\U+00EAn xu\\U+1ED1ng, tr\\U+00E1i sang ph\\U+1EA3i).")
    ("8. Layer / Text style"
     "- Tab Layer/Style ho\\U+1EB7c l\\U+1EC7nh TKLAYER."
     "- Layer: vi\\U+1EC1n b\\U+1EA3ng, ch\\U+1EEF b\\U+1EA3ng, n\\U+00E9t ngang, block TK_n, ch\\U+1EEF thu\\U+1ED9c t\\U+00EDnh."
     "- B\\U+1EA5m Ch\\U+1ECDn \\U+0111\\U+1EC3 l\\U+1EA5y t\\U+1EEB danh s\\U+00E1ch ho\\U+1EB7c pick tr\\U+00EAn b\\U+1EA3n v\\U+1EBD."
     "- T\\U+00EAn layer ch\\U+01B0a c\\U+00F3 s\\U+1EBD t\\U+1EF1 t\\U+1EA1o. Text style \\U+0111\\U+1EC3 tr\\U+1ED1ng = hi\\U+1EC7n h\\U+00E0nh.")
    ("9. S\\U+1EEDa v\\U+00E0 t\\U+1ED5ng h\\U+1EE3p th\\U+00E9p"
     "- TKS (3): s\\U+1EEDa block TK_1 ... TK_9, \\U+0111\\U+1ED5i sang lo\\U+1EA1i kh\\U+00E1c."
     "- TK_8 \\U+0111ai thoi: 2xL1 + 4xL2 + 2 m\\U+00F3c (8 c\\U+1EA1nh theo h\\U+00ECnh c\\U+1ED9t)."
     "- TK_9 \\U+0111ai tr\\U+00F2n: nh\\U+1EADp D v\\U+00E0o L1; d\\U+00E0i = 3.1416 x D + 2 m\\U+00F3c."
     "- TTK: t\\U+1ED5ng h\\U+1EE3p kh\\U+1ED1i l\\U+01B0\\U+1EE3ng theo \\U+0111\\U+01B0\\U+1EDDng k\\U+00EDnh v\\U+00E0 v\\U+1EBD b\\U+1EA3ng."
     "- CDNT: \\U+0111\\U+1EB7t chi\\U+1EC1u d\\U+00E0i n\\U+1ED1i = N x \\U+0111\\U+01B0\\U+1EDDng k\\U+00EDnh (thanh d\\U+00E0i h\\U+01A1n 11700)."
     "  \\U+0110\\U+1EB7t xong ch\\U+1ECDn c\\U+00E1c block th\\U+1ED1ng k\\U+00EA \\U+0111\\U+1EC3 t\\U+00EDnh l\\U+1EA1i.")
    ("10. L\\U+1EC7nh t\\U+1EAFt"
     "- M\\U+1EDF tab L\\U+1EC7nh t\\U+1EAFt (ho\\U+1EB7c g\\U+00F5 TKLENH)."
     "- G\\U+00F5 l\\U+1EC7nh t\\U+1EAFt v\\U+00E0o \\U+00F4 c\\U+1EA1nh l\\U+1EC7nh g\\U+1ED1c, Enter ho\\U+1EB7c b\\U+1EA5m ra ngo\\U+00E0i \\U+00F4."
     "- T\\U+1EF1 l\\U+01B0u, m\\U+1EDF CAD l\\U+1EA7n sau v\\U+1EABn d\\U+00F9ng \\U+0111\\U+01B0\\U+1EE3c. L\\U+1EC7nh g\\U+1ED1c v\\U+1EABn g\\U+00F5 \\U+0111\\U+01B0\\U+1EE3c."
     "- X\\U+00F3a tr\\U+1ED1ng \\U+00F4 \\U+0111\\U+1EC3 b\\U+1ECF l\\U+1EC7nh t\\U+1EAFt."
     "- Reset m\\U+1EB7c \\U+0111\\U+1ECBnh: TKQ, GKTK, 3, TKLS; c\\U+00E1c \\U+00F4 kh\\U+00E1c \\U+0111\\U+1EC3 tr\\U+1ED1ng."
     "- Kh\\U+00F4ng \\U+0111\\U+1EB7t tr\\U+00F9ng l\\U+1EC7nh c\\U+1EE7a CAD ho\\U+1EB7c c\\U+1EE7a lisp kh\\U+00E1c."
     "- B\\U+1EA3n v\\U+1EBD \\U+0111ang m\\U+1EDF s\\U+1EB5n c\\U+1EA7n n\\U+1EA1p l\\U+1EA1i lisp \\U+0111\\U+1EC3 nh\\U+1EADn l\\U+1EC7nh t\\U+1EAFt m\\U+1EDBi.")
    ("11. X\\U+1EED l\\U+00FD s\\U+1EF1 c\\U+1ED1"
     "- H\\U+1ED9p tho\\U+1EA1i hi\\U+1EC7n sai ch\\U+1EEF: g\\U+00F5 TKDAU \\U+0111\\U+1EC3 t\\U+1EAFt / b\\U+1EADt ch\\U+1EEF c\\U+00F3 d\\U+1EA5u."
     "- Ch\\U+1EEF kh\\U+00F4ng d\\U+1EA5u tr\\U+00EAn AutoCAD 2021 tr\\U+1EDF l\\U+00EAn: \\U+0111\\U+1EB7t LISPSYS = 1,"
     "  kh\\U+1EDFi \\U+0111\\U+1ED9ng l\\U+1EA1i CAD."
     "- Kh\\U+00F4ng nh\\U+1EADn block r\\U+1EA3i th\\U+00E9p: ch\\U+1EA1y TKDYN v\\U+00E0 xem d\\U+00F2ng l\\U+1EC7nh."
     "- Thi\\U+1EBFu block TK_n: ki\\U+1EC3m tra Form_cad c\\U+00F9ng th\\U+01B0 m\\U+1EE5c lisp."
     "- L\\U+1ED7i kh\\U+00E1c: ch\\U+1EE5p d\\U+00F2ng l\\U+1EC7nh b\\U+00E1o l\\U+1ED7i v\\U+00E0 ghi r\\U+00F5 l\\U+1EC7nh \\U+0111ang ch\\U+1EA1y.")
    ("12. TKQCK - qu\\U+00E9t c\\U+1EA5u ki\\U+1EC7n \\U+0111\\U+00E3 v\\U+1EBD"
     "- G\\U+00F5 TKQCK (TKCK): hi\\U+1EC7n h\\U+1ED9p tho\\U+1EA1i L\\U+1EDAP B\\U+1EA2O V\\U+1EC6 (m\\U+00F3ng, gi\\U+1EB1ng m\\U+00F3ng, ch\\U+1EDD c\\U+1ED9t, c\\U+1ED9t, d\\U+1EA7m, s\\U+00E0n...)."
     "- Hi\\U+1EC7n t\\U+1EA1i m\\U+1EDBi l\\U+00E0m gi\\U+1EB1ng m\\U+00F3ng (ti\\U+1EC1n t\\U+1ED1 t\\U+00EAn GM, \\U+0111\\U+1ED5i \\U+0111\\U+01B0\\U+1EE3c trong h\\U+1ED9p tho\\U+1EA1i)."
     "- N\\U+00FAt Layer/Style: ch\\U+1ECDn layer ch\\U+1EEF, khung b\\U+00EA t\\U+00F4ng, th\\U+00E9p ch\\U+1EE7, th\\U+00E9p \\U+0111ai (4 m\\U+1EE5c TKQCK trong TKLAYER)."
     "- Ch\\U+1ECDn v\\U+00F9ng (2 g\\U+00F3c) ch\\U+1EE9a c\\U+00E1c chi ti\\U+1EBFt; t\\U+00EAn c\\U+1EA5u ki\\U+1EC7n = text c\\U+00F3 ti\\U+1EC1n t\\U+1ED1 + s\\U+1ED1 (GM.1), d\\U+00F2ng (l = 17900; sl = 02) ngay d\\U+01B0\\U+1EDBi."
     "- Nh\\U+00E3n th\\U+00E9p: 3/g20, 2%%c12 (th\\U+00E9p ch\\U+1EE7); /g8a150 (\\U+0111ai/gi\\U+1EB1ng, s\\U+1ED1 thanh = l / a l\\U+00E0m tr\\U+00F2n l\\U+00EAn)."
     "- Thanh ch\\U+1EE7 d\\U+00E0i = l - 2 x l\\U+1EDBp b\\U+1EA3o v\\U+1EC7; k\\U+00EDch th\\U+01B0\\U+1EDBc \\U+0111ai = khung b\\U+00EA t\\U+00F4ng - 2 x l\\U+1EDBp b\\U+1EA3o v\\U+1EC7."
     "- Tr\\U+01B0\\U+1EDBc khi v\\U+1EBD b\\U+1EA3ng: in danh s\\U+00E1ch nh\\U+1EADn di\\U+1EC7n + \\U+0111\\U+1ED1i t\\U+01B0\\U+1EE3ng b\\U+1ECB b\\U+1ECF qua; Zoom \\U+0111\\U+1EC3 xem l\\U+1ED7i, Nh\\U+1EADp l-sl cho c\\U+1EA5u ki\\U+1EC7n thi\\U+1EBFu."
     "- Kh\\U+00F4ng s\\U+1EEDa h\\U+00ECnh h\\U+1ECDc b\\U+1EA3n v\\U+1EBD g\\U+1ED1c. B\\U+1EA3ng d\\U+00F9ng l\\U+1EA1i TKSANTHANG (TK_2, TK_3, TK_6).")))

(defun tkq:hlp-show (i / l)
  (setq *tkq-hlp-i* i)
  (start_list "body")
  (add_list (tkq:u (car (nth i *tkq-help*))))
  (add_list "")
  (foreach l (cdr (nth i *tkq-help*)) (add_list (tkq:u l)))
  (end_list)
)

;; chuoi -> HTML thuan ASCII
(defun tkq:html (s / p)
  (setq s (tkq:rep-all s "&" "&amp;")
        s (tkq:rep-all s "<" "&lt;")
        s (tkq:rep-all s ">" "&gt;"))
  (while (setq p (vl-string-search "\\U+" s))
    (setq s (strcat (substr s 1 p) "&#x" (substr s (+ p 4) 4) ";" (substr s (+ p 8)))))
  s
)

(defun tkq:rep-all (s a b / p start)
  (setq start 0)
  (while (setq p (vl-string-search a s start))
    (setq s (strcat (substr s 1 p) b (substr s (+ p 1 (strlen a))))
          start (+ p (strlen b))))
  s
)

(defun tkq:hlp-web ( / fn f tp l)
  (setq fn (tkq:tmp "tkthep_huongdan.html"))
  (if (setq f (open fn "w"))
    (progn
      (write-line "<!DOCTYPE html><html><head><meta charset=\"utf-8\"><title>TKTHEP</title><style>body{font-family:Segoe UI,Arial,sans-serif;max-width:820px;margin:24px auto;padding:0 16px;line-height:1.6;color:#222}h1{color:#0b5394;border-bottom:3px solid #0b5394}h2{color:#0b5394;font-size:18px;margin:22px 0 6px;border-bottom:1px solid #ccc}div{white-space:pre-wrap}@media print{h2{break-after:avoid}}</style></head><body>" f)
      (write-line (strcat "<h1>" (tkq:html "TKTHEP - H\\U+01B0\\U+1EDBng d\\U+1EABn s\\U+1EED d\\U+1EE5ng") "</h1>") f)
      (foreach tp *tkq-help*
        (write-line (strcat "<h2>" (tkq:html (car tp)) "</h2>") f)
        (foreach l (cdr tp) (write-line (strcat "<div>" (tkq:html l) "</div>") f)))
      (write-line "</body></html>" f)
      (close f)
      (startapp "explorer" (strcat "\"" (vl-string-translate "/" "\\" fn) "\""))
    )
    (tkq:st "error" "Kh\\U+00F4ng ghi \\U+0111\\U+01B0\\U+1EE3c file h\\U+01B0\\U+1EDBng d\\U+1EABn.")
  )
)

(defun tkq:hlp-init ( / tp)
  (tkq:st "error" "")
  (start_list "topics")
  (foreach tp *tkq-help* (add_list (tkq:u (car tp))))
  (end_list)
  (set_tile "topics" (itoa *tkq-hlp-i*))
  (tkq:hlp-show *tkq-hlp-i*)
  (action_tile "topics" "(tkq:hlp-show (atoi $value))")
  (action_tile "web" "(tkq:hlp-web)")
  (action_tile "back" "(tkq:dlg-tab 1)")
  (action_tile "accept" "(done_dialog 1)")
)

(defun tkq:hlp-dcl (tabs)
  (append
    (list "tkq_hlp : dialog {" "  label = \"TKTHEP - H\\U+01B0\\U+1EDBng d\\U+1EABn s\\U+1EED d\\U+1EE5ng\";")
    tabs
    (list "  : row {"
          "    : list_box { key = \"topics\"; width = 32; height = 24; fixed_width = true; }"
          "    : list_box { key = \"body\"; width = 78; height = 24; }"
          "  }"
          "  : row {"
          "    : button { key = \"web\"; label = \"M\\U+1EDF tr\\U+00EAn tr\\U+00ECnh duy\\U+1EC7t (\\U+0111\\U+1ECDc / in to\\U+00E0n b\\U+1ED9)\"; }"
          "    : button { key = \"back\"; label = \"Quay l\\U+1EA1i thi\\U+1EBFt l\\U+1EADp\"; }"
          "    : button { key = \"accept\"; label = \"Qu\\U+00E9t\"; fixed_width = true; width = 14; }"
          "    : button { key = \"cancel\"; label = \"\\U+0110\\U+00F3ng\"; is_cancel = true; fixed_width = true; width = 14; }"
          "  }"
          "  : text { key = \"error\"; width = 80; }"
          "}"))
)

;; ---------------------------------------------------------------------------
;; Chay hop thoai nhieu tab: 1 = Quet ; 0 = dong ; nil = khong mo duoc
;; ---------------------------------------------------------------------------
(defun tkq:dialog (start / fn id st ok)
  (setq fn (tkq:tmp "tkq_set.dcl"))
  (setq id (if (tkq:dcl-write fn) (load_dialog fn) -1))
  (if (> id 0)
    (progn
      (setq *tkq-tab* start st (+ 10 start) ok T)
      (while (and ok (>= st 10))
        (cond
          ((= *tkq-tab* 4) (setq st (tkq:ls-tabrun id)))
          ((new_dialog (nth (1- *tkq-tab*) '("tkq_set" "tkq_cmd" "tkq_hlp")) id)
           (tkq:st (strcat "t" (itoa *tkq-tab*))
                   (strcat "[ " (nth (1- *tkq-tab*) '("Thi\\U+1EBFt l\\U+1EADp" "L\\U+1EC7nh t\\U+1EAFt" "H\\U+01B0\\U+1EDBng d\\U+1EABn")) " ]"))
           (cond
             ((= *tkq-tab* 1)
              (tkq:dlg-init)
              (action_tile "np" "(tkq:np-mode)")
              (action_tile "accept" "(tkq:dlg-ok)"))
             ((= *tkq-tab* 2) (tkq:al-init))
             (T (tkq:hlp-init)))
           (action_tile "t1" "(tkq:dlg-tab 1)")
           (action_tile "t2" "(tkq:dlg-tab 2)")
           (action_tile "t3" "(tkq:dlg-tab 3)")
           (action_tile "t4" "(tkq:dlg-tab 4)")
           (action_tile "cancel" "(done_dialog 0)")
           (setq st (start_dialog)))
          (T (setq ok nil)))
        (if (and ok (>= st 10)) (setq *tkq-tab* (- st 10))))
      (unload_dialog id)
      (vl-file-delete fn)
      (if ok st))
    (progn (vl-file-delete fn) nil))
)

(defun tkq:setup ( / st)
  (cond
    (*tkq-skip* (setq *tkq-skip* nil) T)
    ((setq st (tkq:dialog 1)) (= st 1))
    (T (princ "\nKhong mo duoc hop thoai, chuyen sang nhap tren dong lenh.")
       (tkq:cmd-ui)))
)

;; mo thang 1 tab (TKLENH, TKHELP) ; bam Quet thi chay tiep TKSANTHANG
(defun tkq:open (tab / st)
  (setq st (tkq:dialog tab))
  (if (= st 1)
    (progn (setq *tkq-skip* T) (c:TKSANTHANG)))
  st
)

(defun c:TKLENH ()
  (if (null (tkq:open 2)) (princ "\nKhong mo duoc hop thoai lenh tat."))
  (princ)
)

(defun tkq:help-print ()
  (princ "\n--- TKTHEP: CAC LENH ---")
  (princ "\n TKSANTHANG (TKQ, TKTHEP_QUET): setup -> quet block thep san TUNG MAT BANG (1 = lop duoi, 2 = lop tren) -> ten cau kien -> so cau kien -> pick diem dat bang")
  (princ "\n TKGHEPKHUNG (GKTK): ghep bang thong ke vao khung (2 bang/khung): chon khung (Enter = KHUNG LAM VIEC) -> text ten ban ve (Enter = mac dinh) -> [Ngang/Doc] -> goc duoi-trai khung dau")
  (princ "\n TKLAYER (TKLS): chon layer + text style (bang, thanh thep, thuoc tinh), co the pick tren ban ve")
  (princ "\n GBTKTHANG: goi bang thong ke trong | GTTTHANG: goi thanh thep TK_n | TKDYN: xem thuoc tinh dong block rai thep")
  (princ "\n TKQCK (TKCK): quet cau kien da ve san (giang mong, giang tuong, dam tuong, lanh to) -> lop bao ve -> danh sach + loi -> bang thong ke")
  (princ "\n TKS: sua/doi loai block thong ke TK_1..TK_9 | TTK: tong hop theo duong kinh | CDNT: chieu dai noi")
  (princ "\n Block TK_n thieu trong ban ve se tu nap tu Form_cad.dxf/.dwg (cung thu muc file lisp)")
  (princ)
)

(defun c:TKHELP ()
  (if (null (tkq:open 3)) (tkq:help-print))
  (princ)
)


;;; ===========================================================================
;;; PHAN MOI : TKQCK - QUET CAU KIEN DA VE SAN -> BANG THONG KE
;;;   Nhan dang cau kien da ve (giang mong GM...) theo LAYER (chon trong TKLAYER):
;;;     qt = chu (ten cau kien, nhan thep, dong "(l = 17900; sl = 02)")
;;;     qb = khung be tong mat cat (pline kin) ; qm = cham thep chu ; qd = thep dai / giang
;;;   Ten cau kien : text co tien to (mac dinh GM) + so, vd "GIANG MONG GM.1"
;;;   Chieu dai + so luong : dong "(l = 17900; sl = 02)" ngay duoi ten
;;;   Thep chu : nhan "3/g20", "2%%c12" ; chieu dai thanh = l - 2 x lop bao ve
;;;   Dai/giang: nhan "/g8a150" ; so thanh = l / a (lam tron len) ; dai kin = TK_6, giang ho = TK_3
;;;   Kich thuoc dai = khung be tong - 2 x lop bao ve
;;;   Lop bao ve nhap trong hop thoai TKQCK TRUOC khi thong ke (luu lai trong registry).
;;;   Khong sua hinh hoc ban ve goc; in danh sach + loi (zoom/highlight) truoc khi ve bang.
;;; ===========================================================================
(setq *tkc-cov-items*
  '(("mong" "M\\U+00F3ng (m\\U+00F3ng \\U+0111\\U+01A1n, m\\U+00F3ng b\\U+0103ng)" 50.0)
    ("gmong" "Gi\\U+1EB1ng m\\U+00F3ng" 35.0)
    ("gtuong" "Gi\\U+1EB1ng t\\U+01B0\\U+1EDDng" 15.0)
    ("dtuong" "D\\U+1EA7m t\\U+01B0\\U+1EDDng" 25.0)
    ("chocot" "Ch\\U+1EDD c\\U+1ED9t / c\\U+1ED5 c\\U+1ED9t" 25.0)
    ("cot" "C\\U+1ED9t" 25.0)
    ("dam" "D\\U+1EA7m" 25.0)
    ("san" "S\\U+00E0n" 15.0)
    ("lanhto" "Lanh t\\U+00F4" 20.0)
    ("khac" "Kh\\U+00E1c" 25.0)))
(if (null *tkc-cov*) (setq *tkc-cov* (mapcar '(lambda (x) (cons (car x) (caddr x))) *tkc-cov-items*)))
;; tien to ten theo tung loai cau kien (cach nhau dau phay) ; loai da ho tro quet: *tkc-impl*
(if (null *tkc-pf*)
  (setq *tkc-pf* '(("mong" . "") ("gmong" . "GM") ("gtuong" . "GT") ("dtuong" . "DT") ("chocot" . "")
                   ("cot" . "") ("dam" . "") ("san" . "") ("lanhto" . "LT") ("khac" . ""))))
(setq *tkc-impl* '("gmong" "gtuong" "dtuong" "lanhto"))
(defun tkc:pf (key) (cond ((cdr (assoc key *tkc-pf*))) ("")))
(if (null *tkc-usc*) (setq *tkc-usc* 1.0))
(if (null *tkc-auto*) (setq *tkc-auto* T))   ; tu nhan dien layer theo ten + hinh dang
;; mong thep chu: (so dau mong 0/1/2 . chieu dai mong mm) cho lop tren / lop duoi
;; mong thep chu theo tung loai cau kien va lop: ("loai.t"/"loai.b" so-dau-mong chieu-dai tru-lop-bao-ve)
(setq *tkc-hk-def* '(("gmong.t" 0 100.0 0) ("gmong.b" 0 100.0 0) ("gtuong.t" 0 100.0 0) ("gtuong.b" 0 100.0 0)
                     ("dtuong.t" 0 100.0 0) ("dtuong.b" 0 100.0 0) ("lanhto.t" 2 100.0 3) ("lanhto.b" 0 100.0 0)))
(if (or (null *tkc-hk*) (not (assoc "lanhto.t" *tkc-hk*))) (setq *tkc-hk* *tkc-hk-def*))
(defun tkc:hk (ck z / v) (if (setq v (cdr (assoc (strcat ck "." z) *tkc-hk*))) v (list 0 100.0 0)))
(defun tkc:hk-set (ck z n l c)
  (if (assoc (strcat ck "." z) *tkc-hk*)
    (setq *tkc-hk* (subst (list (strcat ck "." z) n l c) (assoc (strcat ck "." z) *tkc-hk*) *tkc-hk*))
    (setq *tkc-hk* (append *tkc-hk* (list (list (strcat ck "." z) n l c))))))
(setq *tkc-rr* 6000.0     ; tam doc toi da tu ten cau kien len den cac doi tuong cua no (don vi ban ve)
      *tkc-wf* 1.0        ; he so rong vung ngang cua 1 cau kien
      *tkc-ctx* nil *tkc-mems* nil *tkc-probs* nil)
;; luu y: *tkq-ls-items* da them qt qb qm qd (xem phan layer)

(setq *tkq-lsp-names* (append (list "4. THANG -TKTHEP + QUET TK SAN - V9.LSP" "4. THANG -TKTHEP + QUET TK SAN - V8.LSP" "4. THANG -TKTHEP + QUET TK SAN - V7.LSP" "4. THANG -TKTHEP + QUET TK SAN - V6.LSP" "4. THANG -TKTHEP + QUET TK SAN - V5.LSP" "4. THANG -TKTHEP + QUET TK SAN - V4.LSP" "4. THANG -TKTHEP + QUET TK SAN - V3.LSP" "4. THANG -TKTHEP + QUET TK SAN - V2.LSP" "4. THANG -TKTHEP + QUET TK SAN - V1.LSP" "5. THANG -TKTHEP + QUET TK.LSP" "4. THANG -TKTHEP + QUET TK SAN.LSP") *tkq-lsp-names*))

(defun tkc:cov (key) (tk:nz (cdr (assoc key *tkc-cov*)) 25.0))

;; chuoi "a,b,c" -> ("a" "b" "c") (bo khoang trang)
(defun tkc:csv (s / r k)
  (while (setq k (vl-string-search "," s))
    (setq r (cons (vl-string-trim " " (substr s 1 k)) r) s (substr s (+ k 2))))
  (setq r (cons (vl-string-trim " " s) r))
  (vl-remove "" (reverse r))
)

(defun tkc:cfg-save ( / s x)
  (setq s "")
  (foreach x *tkc-cov* (setq s (strcat s (car x) "=" (rtos (cdr x) 2 2) "|")))
  (foreach x *tkc-hk* (setq s (strcat s "hk_" (car x) "=" (itoa (cadr x)) "," (rtos (caddr x) 2 1) "," (itoa (cadddr x)) "|")))
  (foreach x *tkc-pf* (setq s (strcat s "pf_" (car x) "=" (vl-string-translate "," ";" (cdr x)) "|")))
  (setq s (strcat s "auto=" (if *tkc-auto* "1" "0") "|usc=" (rtos *tkc-usc* 2 4)))
  (tkq:reg-write "QckCfg" s)
)

(defun tkc:cfg-load ( / v it p k val x)
  (if (setq v (tkq:reg-read "QckCfg"))
    (foreach it (tkq:split v)
      (if (setq p (vl-string-search "=" it))
        (progn
          (setq k (substr it 1 p) val (substr it (+ p 2)))
          (cond
            ((assoc k *tkc-cov*)
             (if (and (setq x (tk:num val)) (>= x 0))
               (setq *tkc-cov* (subst (cons k x) (assoc k *tkc-cov*) *tkc-cov*))))
            ((and (> (strlen k) 3) (= (substr k 1 3) "hk_"))
             (setq x (tkc:csv val))
             (if (>= (length x) 2)
               (tkc:hk-set (substr k 4 (- (strlen k) 5)) (substr k (- (strlen k) 0)) (max 0 (min 2 (atoi (car x)))) (max 0.0 (tk:nz (tk:num (cadr x)) 0.0))
                           (if (caddr x) (max 0 (min 3 (atoi (caddr x)))) 0))))
            ((= k "auto") (setq *tkc-auto* (/= val "0")))
            ((= k "usc") (if (and (setq x (tk:num val)) (> x 0)) (setq *tkc-usc* x)))
            ((and (> (strlen k) 3) (= (substr k 1 3) "pf_") (assoc (substr k 4) *tkc-pf*))
             (setq *tkc-pf* (subst (cons (substr k 4) (vl-string-translate ";" "," val)) (assoc (substr k 4) *tkc-pf*) *tkc-pf*))))))))
)

;; ---------------------------------------------------------------------------
;; Doc chuoi
;; ---------------------------------------------------------------------------
;; day chu so bat dau tai vi tri i (1-based): (gia-tri . vi-tri-ke-tiep) hoac nil
(defun tkc:digs (u i / j)
  (setq j i)
  (while (and (<= j (strlen u)) (wcmatch (substr u j 1) "#")) (setq j (1+ j)))
  (if (> j i) (cons (atoi (substr u i (- j i))) j))
)

(defun tkc:rmall (u k)
  (while (vl-string-search k u) (setq u (vl-string-subst "" k u)))
  u
)

;; thay ky hieu phi (%%C, /G, \U+00D8, ky tu > 127) bang "@" ; u da in hoa
(defun tkc:phi (u / k r i c)
  (foreach k '("%%C" "/G" "\\U+00D8" "\\U+00F8")
    (while (vl-string-search k u) (setq u (vl-string-subst "@" k u))))
  (setq r "" i 1)
  (repeat (strlen u)
    (setq c (substr u i 1) i (1+ i))
    (setq r (strcat r (if (> (ascii c) 127) "@" c))))
  r
)

;; nhan thep: "3/g20" -> (3 20 0) ; "/g8a150" -> (1 8 150) ; "2%%c10a200" -> (2 10 200) ; khong dung dang -> nil
(defun tkc:parse1 (s / u r1 r2 r3 i cnt dia)
  (if (and s (= (type s) 'STR))
    (progn
      (setq u (strcase s))
      (setq u (tkc:rmall (tkc:rmall (tkc:rmall u "%%U") "%%O") " "))
      (setq u (tkc:phi u))
      (setq i 1 cnt 1)
      (if (setq r1 (tkc:digs u 1)) (setq cnt (car r1) i (cdr r1)))
      (if (and (= (substr u i 1) "@") (setq r2 (tkc:digs u (1+ i))))
        (progn
          (setq dia (car r2) i (cdr r2))
          (if (and (> cnt 0) (member dia *tk-dia*))
            (cond
              ((> i (strlen u)) (list cnt dia 0))
              ((and (= (substr u i 1) "A") (setq r3 (tkc:digs u (1+ i))) (> (cdr r3) (strlen u)) (> (car r3) 0))
               (list cnt dia (car r3)))))))))
)

;; chuoi co ky hieu phi nhung khong doc duoc -> T
(defun tkc:phi-like (s / u)
  (setq u (strcase s))
  (wcmatch u "*%%C#*,*/G#*")
)

;; "(l = 17900; sl = 02)" -> (17900.0 2.0) hoac nil
(defun tkc:lsl (s / u p l sl)
  (setq u (strcase s))
  (setq u (tkc:rmall (tkc:rmall (tkc:rmall u " ") "(") ")"))
  (setq u (vl-string-translate ":," "=;" u))
  (if (and (= (substr u 1 2) "L=") (setq p (vl-string-search "SL=" u)) (> p 2))
    (progn
      (setq l (distof (vl-string-right-trim ";" (substr u 3 (- p 2))) 2)
            sl (distof (substr u (+ p 4)) 2))
      (if (and l sl (> l 0) (> sl 0)) (list l sl))))
)

;; tim tien to pfx (in hoa) trong u (in hoa): truoc khong phai chu cai, sau la [. hoac cach] + so
;; tra ve ten (vd "GM.1") hoac nil
(defun tkc:tok (u pfx / p n j c k ok nm)
  (setq p 0 n (strlen pfx))
  (while (and (null ok) (setq p (vl-string-search pfx u p)))
    (setq j (+ p n 1))
    (if (or (= p 0) (not (wcmatch (substr u p 1) "@")))
      (progn
        (setq c (substr u j 1))
        (setq k (if (member c '("." " ")) (1+ j) j))
        (if (wcmatch (substr u k 1) "#")
          (progn
            (setq nm (strcat pfx (if (= c ".") "." "")))
            (while (and (<= k (strlen u)) (wcmatch (substr u k 1) "#,@"))
              (setq nm (strcat nm (substr u k 1)) k (1+ k)))
            (setq ok nm)))))
    (if (null ok) (setq p (1+ p))))
  ok
)

(defun tkc:title-info (s / u r p key)
  (setq u (strcase s))
  (foreach cd '("%%U" "%%O")
    (while (setq p (vl-string-search cd u)) (setq u (strcat (substr u 1 p) " " (substr u (+ p 4))))))
  (foreach it *tkc-pf*
    (foreach k (tkc:csv (strcase (cdr it)))
      (if (null r) (setq r (tkc:tok u k)))
      (if (and (null r) (>= (strlen u) (strlen k)) (= (substr u (- (strlen u) (strlen k) -1)) k)
               (or (= (strlen u) (strlen k)) (not (wcmatch (substr u (- (strlen u) (strlen k))) "@*"))))
        (setq r k))
      (if (and r (null key)) (setq key (car it)))))
  (if r (cons r key))
)

;; bo ma dinh dang cua MTEXT
(defun tkc:mtstrip (s / p q)
  (while (setq p (vl-string-search "\\P" s))
    (setq s (strcat (substr s 1 p) " " (substr s (+ p 3)))))
  (setq p 0)
  (while (setq p (vl-string-search "\\" s p))
    (if (and (< (1+ p) (strlen s)) (wcmatch (substr s (+ p 2) 1) "@") (setq q (vl-string-search ";" s p)))
      (setq s (strcat (substr s 1 p) (substr s (+ q 2))))
      (setq p (1+ p))))
  (vl-string-translate "{}" "  " s)
)

(defun tkc:txtstr (ed / s)
  (setq s (cdr (assoc 1 ed)))
  (if (= (cdr (assoc 0 ed)) "MTEXT")
    (setq s (tkc:mtstrip (strcat (apply 'strcat (mapcar 'cdr (vl-remove-if-not '(lambda (x) (= (car x) 3)) ed))) s))))
  (if s s "")
)

;; (cx cy x1 y1 x2 y2) cua doi tuong
(defun tkc:ctr (e ed / bb p)
  (if (setq bb (tkq:bb e))
    (list (* 0.5 (+ (car bb) (caddr bb))) (* 0.5 (+ (cadr bb) (cadddr bb))) (car bb) (cadr bb) (caddr bb) (cadddr bb))
    (progn
      (setq p (cdr (assoc 10 ed)))
      (list (car p) (cadr p) (car p) (cadr p) (car p) (cadr p))))
)

(defun tkc:ceil (x)
  (if (> (- x (fix x)) 1e-9) (1+ (fix x)) (fix x))
)

;; ---------------------------------------------------------------------------
;; Quet vung chon -> danh sach doi tuong theo vai tro (layer)
;; ---------------------------------------------------------------------------
(defun tkc:same (a b) (= (strcase a) (strcase b)))

;; tra ve (txts concs stirs mks)
;; txts = (e str cx cy) ; concs = (e cx cy x1 y1 x2 y2) ; stirs = (e cx cy x1 y1 x2 y2 kin) ; mks = (e cx cy)

;; ti le ve cua kich thuoc dim: so hien thi / do dai that (DIMLFAC hoac chu ghi de)
(defun tkc:dim-scale (e / o m ov lf r)
  (setq o (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
  (if (not (vl-catch-all-error-p o))
    (progn
      (setq m (vl-catch-all-apply 'vla-get-measurement (list o)))
      (setq ov (vl-catch-all-apply 'vla-get-textoverride (list o)))
      (setq lf (vl-catch-all-apply 'vla-get-linearscalefactor (list o)))
      (if (vl-catch-all-error-p m) (setq m nil))
      (if (vl-catch-all-error-p ov) (setq ov ""))
      (if (vl-catch-all-error-p lf) (setq lf nil))
      (cond
        ((and m (> m 1.0) ov (/= ov "") (/= ov "<>") (setq r (distof ov 2)) (> r 0)) (/ r m))
        ((and lf (> lf 0)) lf)
        (T 1.0))))
)


;; moc dai C / giang (TK_3): trong luc TKQCK ve bang co the dung 6d (toi thieu 50) thay vi bang moc cua TKTHEP
(setq *tkc-h6* T *tkc-h6act* nil)
(defun tk:hook3 (dk l1)
  (if *tkc-h6act* (max 50.0 (* 6.0 dk)) (tk:hook dk l1)))

(defun tkc:in (ly a b) (or (tkc:same ly a) (tkc:same ly b)))

;; tu nhan vai tro cua layer theo ten (khong phan biet hoa thuong): "b" khung be tong, "d" dai/giang, "m" thep chu, nil = bo qua
(defun tkc:arole (ly / u)
  (setq u (strcase ly T))
  (cond
    ((wcmatch u "*dim*,*defpoint*,*hatch*,*hacth*,*ghichu*,*ghi chu*,*note*") nil)
    ((wcmatch u "*steel2*,*thep2*,*stirrup*,*dai*") "d")
    ((wcmatch u "*steel1*,*thep1*,*thepchu*,*thep chu*,*main*,*steel*,*thep*") "m")
    ((wcmatch u "*bo#*,*-bo*,*_bo*,*betong*,*be tong*,*concrete*") "b")
    (T nil))
)

(setq *tkc-lyr* nil)
(defun tkc:lyr-add (role ly)
  (if (not (member (cons role (strcase ly)) *tkc-lyr*)) (setq *tkc-lyr* (cons (cons role (strcase ly)) *tkc-lyr*))))

(defun tkc:collect (ss / i e ed ty ly c lt lb lm ld txts concs stirs mks cl lns lt2 rl txt bb)
  (setq lt (tkq:ls "qt") lb (tkq:ls "qb") lm (tkq:ls "qm") ld (tkq:ls "qd") i 0 *tkc-lyr* nil *tkc-th* nil *tkc-dm* nil)
  (setq lt2 (tkq:ls "qn"))
  (repeat (sslength ss)
    (setq e (ssname ss i) ed (entget e) ty (cdr (assoc 0 ed)) ly (cdr (assoc 8 ed)) i (1+ i))
    (setq txt (member ty '("TEXT" "MTEXT")))
    (if (equal ty "DIMENSION")
      (progn
        (setq c (tkc:dim-scale e))
        (if c (progn (setq bb (tkc:ctr e ed)) (setq *tkc-dm* (cons (list (car bb) (cadr bb) c) *tkc-dm*))))))
    (setq rl
      (cond
        (*tkc-auto*
         (if txt
           (if (not (wcmatch (strcase ly T) "*ghichu*,*ghi chu*,*note*,*dim*")) "t")
           (tkc:arole ly)))
        (txt (if (tkc:in ly lt lt2) "t"))
        ((tkc:same ly lb) "b")
        ((tkc:same ly ld) "d")
        ((tkc:same ly lm) "m")))
    (if rl (tkc:lyr-add rl ly))
    (cond
      ((and txt (equal rl "t"))
       (setq c (tkc:ctr e ed))
       (setq txts (cons (list e (tkc:txtstr ed) (car c) (cadr c)) txts))
       (setq *tkc-th* (cons (cons e (cond ((cdr (assoc 40 ed))) (1 0.0))) *tkc-th*)))
      ((and (equal ty "LINE") (equal rl "b"))
       (setq lns (cons (list e (cdr (assoc 10 ed)) (cdr (assoc 11 ed))) lns)))
      ((and (member ty '("LWPOLYLINE" "POLYLINE")) (equal rl "b"))
       (if (= 1 (logand 1 (cond ((cdr (assoc 70 ed))) (1 0))))
         (setq concs (cons (cons e (tkc:ctr e ed)) concs))))
      ((and (member ty '("LWPOLYLINE" "POLYLINE")) (equal rl "d"))
       (setq cl (= 1 (logand 1 (cond ((cdr (assoc 70 ed))) (1 0)))))
       (setq stirs (cons (append (list e) (tkc:ctr e ed) (list cl)) stirs)))
      ((equal rl "m")
       (if (member ty '("LWPOLYLINE" "POLYLINE" "CIRCLE" "INSERT" "POINT" "ARC" "SOLID"))
         (progn (setq c (tkc:ctr e ed))
                (if (not (vl-some '(lambda (m) (and (< (abs (- (cadr m) (car c))) 0.5) (< (abs (- (caddr m) (cadr c))) 0.5))) mks))
                  (setq mks (cons (list e (car c) (cadr c)) mks))))))))
  (list (reverse txts) (reverse concs) (reverse stirs) (reverse mks) (reverse lns))
)

;; tieu de gan nhat nam duoi diem (dy = cy - ycuatieude trong [lo,hi]) va lech ngang <= W
(defun tkc:owner (cx cy titles lo hi mode / best bd i d)
  (setq i 0)
  (foreach tt titles
    (setq d (distance (list cx cy) (list (nth 2 tt) (nth 3 tt))))
    (if (and (<= d (if (equal hi 0.0) 900.0 *tkc-rr*)) (or (null bd) (< d bd)))
      (setq best i bd d))
    (setq i (1+ i)))
  best
)


;; so hieu thanh trong vong tron (1, 1A, 12, 2B)
(defun tkc:bubble (s / u n)
  (setq u (strcase (vl-string-trim " " s)) n (strlen u))
  (and (>= n 1) (<= n 3)
       (wcmatch (substr u 1 1) "#")
       (cond ((= n 1) T)
             ((= n 2) (wcmatch (substr u 2 1) "#,[A-Z]"))
             (T (and (wcmatch (substr u 2 1) "#") (wcmatch (substr u 3 1) "[A-Z]")))))
)

;; so thu tu: 1 < 1A < 2 < 10
(defun tkc:mk-lt (a b / na nb)
  (setq na (atoi a) nb (atoi b))
  (if (= na nb) (< (strcase a) (strcase b)) (< na nb))
)

;; gan so hieu (vong tron) cho tung nhan thep cua cau kien k: tra ve ((nhan . "1A") ...) neu nhan nao cung co so, khong thi nil
(defun tkc:bubbles (labs txts k / nums prs res used x n d ok vals bb)
  (setq nums (vl-remove-if-not '(lambda (t1) (and (equal (nth 4 t1) k) (equal (nth 5 t1) "num"))) txts))
  (if (and labs nums (>= (length nums) (length labs)))
    (progn
      (foreach x labs
        (foreach n nums
          (setq bb (tkq:bb (car x)))
          (if (null bb) (setq bb (list (nth 2 x) (nth 3 x) (nth 2 x) (nth 3 x))))
          (setq d (+ (max 0.0 (- (car bb) (nth 2 n)) (- (nth 2 n) (caddr bb)))
                     (* 3.0 (abs (- (nth 3 n) (nth 3 x))))))
          (if (< d 1200.0) (setq prs (cons (list d x n) prs)))))
      (setq prs (vl-sort prs '(lambda (a b) (< (car a) (car b)))))
      (foreach p prs
        (if (and (not (assoc (cadr p) res)) (not (member (caddr p) used)))
          (setq res (cons (cons (cadr p) (strcase (vl-string-trim " " (cadr (caddr p))))) res)
                used (cons (caddr p) used))))
      (setq ok (= (length res) (length labs)) vals nil)
      (if ok
        (foreach r res
          (if (member (cdr r) vals) (setq ok nil) (setq vals (cons (cdr r) vals)))))
      (if ok res)))
)

;; tiet dien be tong quanh dai kin (lanh to L / chu T): gan nhat moi phia cua dai trong cac LINE be tong
;; ls = ((p1 p2) ...), st = dai kin ; phia khong co net thi lay khoang cach trung vi cua cac phia con lai
(defun tkc:sec-box (ls st / sx1 sy1 sx2 sy2 cx cy l x1 y1 x2 y2 gt gb gl gr gs g lim)
  (setq sx1 (nth 3 st) sy1 (nth 4 st) sx2 (nth 5 st) sy2 (nth 6 st) cx (nth 1 st) cy (nth 2 st)
        lim (* 0.6 (min (- sx2 sx1) (- sy2 sy1))))
  (foreach l ls
    (setq x1 (car (car l)) y1 (cadr (car l)) x2 (car (cadr l)) y2 (cadr (cadr l)))
    (cond
      ((and (< (abs (- y1 y2)) 0.5) (> (abs (- x1 x2)) 5.0) (<= (min x1 x2) cx) (>= (max x1 x2) cx))
       (if (and (> y1 sy2) (<= (- y1 sy2) lim) (or (null gt) (< (- y1 sy2) gt))) (setq gt (- y1 sy2)))
       (if (and (< y1 sy1) (<= (- sy1 y1) lim) (or (null gb) (< (- sy1 y1) gb))) (setq gb (- sy1 y1))))
      ((and (< (abs (- x1 x2)) 0.5) (> (abs (- y1 y2)) 5.0) (<= (min y1 y2) cy) (>= (max y1 y2) cy))
       (if (and (> x1 sx2) (<= (- x1 sx2) lim) (or (null gr) (< (- x1 sx2) gr))) (setq gr (- x1 sx2)))
       (if (and (< x1 sx1) (<= (- sx1 x1) lim) (or (null gl) (< (- sx1 x1) gl))) (setq gl (- sx1 x1))))))
  (setq gs (vl-sort (vl-remove nil (list gt gb gl gr)) '<))
  (if gs
    (progn
      (setq g (nth (/ (length gs) 2) gs))
      (list (- sx1 (if gl gl g)) (- sy1 (if gb gb g)) (+ sx2 (if gr gr g)) (+ sy2 (if gt gt g)))))
)

;; thep chu o vung zn (t/b/m) co nam trong dai kin (dai vuong) khong
(defun tkc:enclosed (zn conc mks stirs k / ms n in h y1 y2)
  (if conc
    (progn
      (setq h (- (nth 6 conc) (nth 4 conc)) y1 (nth 4 conc) y2 (nth 6 conc))
      (setq ms (vl-remove-if-not
                 '(lambda (m) (and (equal (nth 3 m) k)
                                   (>= (nth 1 m) (nth 3 conc)) (<= (nth 1 m) (nth 5 conc))
                                   (>= (nth 2 m) y1) (<= (nth 2 m) y2)
                                   (cond ((= zn "t") (> (nth 2 m) (+ y1 (* h 0.6667))))
                                         ((= zn "b") (< (nth 2 m) (+ y1 (* h 0.3333))))
                                         (T (and (>= (nth 2 m) (+ y1 (* h 0.3333))) (<= (nth 2 m) (+ y1 (* h 0.6667))))))))
                 mks))
      (setq n 0)
      (foreach m ms
        (if (vl-some '(lambda (st) (and (equal (nth 7 st) k) (nth 8 st)
                                        (>= (nth 1 m) (- (nth 3 st) 1.0)) (<= (nth 1 m) (+ (nth 5 st) 1.0))
                                        (>= (nth 2 m) (- (nth 4 st) 1.0)) (<= (nth 2 m) (+ (nth 6 st) 1.0))))
                     stirs)
          (setq n (1+ n))))
      (and ms (>= (* 2 n) (length ms)))))
)

;; tong hop 1 cau kien k (ctx = (titles txts concs stirs mks), ov = (l . sl) nhap tay hoac nil)
;; tra ve danh sach lien ket: name e pos l sl rows err warn desc
;; phan vung thep chu cho tung nhan: doi chieu so thanh cua nhan (sap theo y giam) voi cac hang cham thep trong khung be tong
;; tra ve danh sach (nhan . "t"/"b"/"m") ; khong khop thi dung vi tri nhan theo 3 phan khung be tong
(defun tkc:zones-old (labs mks conc k / ys rows y tol lb j res zn hh2 cnt)
  (setq hh2 (- (nth 6 conc) (nth 4 conc)) tol (* 0.1 hh2))
  (setq ys (vl-sort (mapcar 'caddr
             (vl-remove-if-not '(lambda (m) (and (equal (nth 3 m) k)
                                  (>= (nth 1 m) (nth 3 conc)) (<= (nth 1 m) (nth 5 conc))
                                  (>= (nth 2 m) (nth 4 conc)) (<= (nth 2 m) (nth 6 conc)))) mks))
             '>))
  (foreach y ys
    (if (and rows (< (abs (- y (car (car rows)))) tol))
      (setq rows (cons (cons (car (car rows)) (1+ (cdr (car rows)))) (cdr rows)))
      (setq rows (cons (cons y 1) rows))))
  (setq rows (reverse rows))
  (setq lb (vl-sort (vl-remove-if-not '(lambda (x) (= (caddr (nth 6 x)) 0)) labs) '(lambda (a b) (> (nth 3 a) (nth 3 b)))))
  (setq j 0)
  (foreach x lb
    (setq cnt (car (nth 6 x)))
    (cond
      ((and (< j (length rows)) (= (cdr (nth j rows)) cnt) (>= (length rows) 2))
       (setq zn (cond ((= j 0) "t") ((= j (1- (length rows))) "b") (T "m")) j (1+ j)))
      ((> (nth 3 x) (+ (nth 4 conc) (* hh2 0.6667))) (setq zn "t"))
      ((< (nth 3 x) (+ (nth 4 conc) (* hh2 0.3333))) (setq zn "b"))
      (T (setq zn "m")))
    (setq res (cons (cons x zn) res)))
  res
)

(defun tkc:za (lb rows used acc cost / x cnt i j nu d r)
  (if (null lb)
    (if (and (equal used (mapcar 'cadr rows)) (or (null *tkc-zbest*) (< cost (car *tkc-zbest*))))
      (setq *tkc-zbest* (cons cost (reverse acc))))
    (progn
      (setq x (car lb) cnt (car (nth 6 x)) i 0)
      (foreach r rows
        (if (<= (+ (nth i used) cnt) (cadr r))
          (progn
            (setq j -1 nu (mapcar '(lambda (u) (setq j (1+ j)) (if (= j i) (+ u cnt) u)) used))
            (setq d (distance (list (nth 2 x) (nth 3 x)) (list (nth 3 r) (car r))))
            (tkc:za (cdr lb) rows nu (cons (cons x i) acc) (+ cost d))))
        (setq i (1+ i)))))
)

;; tra ve danh sach (nhan zone enc): enc = T neu hang thep nam trong dai kin, "?" neu chua biet (dung tkc:enclosed)
;; hang thep tach theo tung dai kin; ghep nhan voi hang theo so thanh + khoang cach (nhan - hang) nho nhat
(defun tkc:zones (labs mks conc k stirs / hh2 tol cs mm grp m gid j st g rw rows lb nr res p i)
  (setq hh2 (- (nth 6 conc) (nth 4 conc)) tol (* 0.1 hh2))
  (setq cs (vl-remove-if-not '(lambda (st) (and (equal (nth 7 st) k) (nth 8 st))) stirs))
  (setq mm (vl-remove-if-not '(lambda (m) (and (equal (nth 3 m) k)
                                  (>= (nth 1 m) (nth 3 conc)) (<= (nth 1 m) (nth 5 conc))
                                  (>= (nth 2 m) (nth 4 conc)) (<= (nth 2 m) (nth 6 conc)))) mks))
  (foreach m mm
    (setq gid -1 j 0)
    (foreach st cs
      (if (and (= gid -1) (>= (nth 1 m) (- (nth 3 st) 1.0)) (<= (nth 1 m) (+ (nth 5 st) 1.0))
               (>= (nth 2 m) (- (nth 4 st) 1.0)) (<= (nth 2 m) (+ (nth 6 st) 1.0)))
        (setq gid j))
      (setq j (1+ j)))
    (if (setq g (assoc gid grp))
      (setq grp (subst (cons gid (cons m (cdr g))) g grp))
      (setq grp (cons (list gid m) grp))))
  (foreach g grp
    (setq rw nil)
    (foreach m (vl-sort (cdr g) '(lambda (a b) (> (nth 2 a) (nth 2 b))))
      (if (and rw (< (abs (- (nth 2 m) (car (car rw)))) tol))
        (setq rw (cons (list (car (car rw)) (1+ (cadr (car rw))) (+ (caddr (car rw)) (nth 1 m))) (cdr rw)))
        (setq rw (cons (list (nth 2 m) 1 (nth 1 m)) rw))))
    (foreach p rw
      (setq rows (cons (list (car p) (cadr p) (>= (car g) 0) (/ (caddr p) (cadr p))) rows))))
  (setq rows (vl-sort rows '(lambda (a b) (> (car a) (car b)))))
  (setq lb (vl-remove-if-not '(lambda (x) (= (caddr (nth 6 x)) 0)) labs) nr (length rows))
  (setq *tkc-zbest* nil)
  (if (and (>= nr 2) lb (<= (expt (float nr) (length lb)) 20000.0))
    (tkc:za lb rows (mapcar '(lambda (r) 0) rows) nil 0.0))
  (if *tkc-zbest*
    (foreach p (cdr *tkc-zbest*)
      (setq i (cdr p))
      (setq res (cons (list (car p)
                            (cond ((= i 0) "t") ((= i (1- nr)) "b") (T "m"))
                            (nth 2 (nth i rows))) res)))
    (setq res (mapcar '(lambda (p) (list (car p) (cdr p) "?")) (tkc:zones-old labs mks conc k))))
  res
)

(defun tkc:mk (k ctx ov / titles txts concs stirs mks tt name l sl lsl c cov usc
                mains labs conc best sc cnt n a b h w hh lbar rows err warn desc sp
                cl op mx stir tie tl k2 mk0 nmk x zn hh2 dd hk ne hl zt zmap ckey cmode hm sec sw sh bub zz enc mkn key)
  (setq titles (nth 0 ctx) txts (nth 1 ctx) concs (nth 2 ctx) stirs (nth 3 ctx) mks (nth 4 ctx))
  (setq tt (nth k titles) name (nth 1 tt)
        ckey (nth 5 tt) cov (tkc:cov ckey) usc (* *tkc-usc* (cond ((cdr (assoc k *tkc-scl*))) (1.0))))
  (if (not (member ckey *tkc-impl*))
    (setq err (cons "Loai cau kien nay chua ho tro quet (da nhan ten theo tien to)" err)))
  ;; chieu dai + so luong
  (setq lsl (vl-some '(lambda (x) (if (and (equal (nth 4 x) k) (equal (nth 5 x) "lsl")) x)) txts))
  (cond
    (ov (setq l (car ov) sl (cdr ov)))
    (lsl (setq l (car (nth 6 lsl)) sl (cadr (nth 6 lsl)))))
  (if (null l) (setq err (cons "Thieu dong (l = ...; sl = ...) duoi ten cau kien" err)))
  ;; nhan thep
  (foreach x txts
    (if (and (equal (nth 4 x) k) (equal (nth 5 x) "spec"))
      (setq labs (cons x labs))))
  (setq labs (reverse labs))
  (if (null labs) (setq err (cons "Khong co nhan thep (vd 3/g20, /g8a150) trong vung cau kien" err)))
  ;; khung be tong
  (setq best nil)
  (foreach c concs
    (if (equal (nth 7 c) k)
      (progn
        (setq nmk (length (vl-remove-if-not
                            '(lambda (m) (and (equal (nth 3 m) k)
                                              (>= (nth 1 m) (nth 3 c)) (<= (nth 1 m) (nth 5 c))
                                              (>= (nth 2 m) (nth 4 c)) (<= (nth 2 m) (nth 6 c))))
                            mks)))
        (setq sc (+ (* nmk 1e9) (* (- (nth 5 c) (nth 3 c)) (- (nth 6 c) (nth 4 c)))))
        (if (or (null best) (> sc (car best))) (setq best (list sc c nmk))))))
  (if best
    (setq conc (cadr best) nmk (caddr best) w (* usc (- (nth 5 conc) (nth 3 conc))) hh (* usc (- (nth 6 conc) (nth 4 conc))))
    (setq nmk 0))
  ;; tiet dien quanh dai kin (khac khung be tong khi mat cat chu L/T): dung cho kich thuoc dai va chieu dai moc
  (setq sec (if conc (nth 8 conc)) sw w sh hh)
  (if sec (setq sw (* usc (- (nth 2 sec) (nth 0 sec))) sh (* usc (- (nth 3 sec) (nth 1 sec)))))
  (if conc (setq zmap (tkc:zones labs mks conc k stirs)))
  (setq bub (tkc:bubbles labs txts k))
  ;; thep chu: nhom theo (vung, duong kinh). vung: "t" tren, "b" duoi, "m" giua (theo vi tri nhan so voi khung be tong)
  (foreach x labs
    (setq c (nth 6 x))
    (if (= (caddr c) 0)
      (progn
        (setq zz (if conc (cdr (assoc x zmap)) (list "x" nil)))
        (setq zn (car zz) enc (cadr zz))
        (if (equal enc "?") (setq enc (tkc:enclosed zn conc mks stirs k)))
        (setq mkn (if bub (cdr (assoc x bub)) ""))
        (setq key (list zn (cadr c) mkn enc))
        (if (setq a (assoc key mains))
          (setq mains (subst (cons key (+ (cdr a) (car c))) a mains))
          (setq mains (cons (cons key (car c)) mains))))))
  (setq mains (vl-sort mains '(lambda (p q)
                (cond (bub (tkc:mk-lt (caddr (car p)) (caddr (car q))))
                      ((equal (cadr (car p)) (cadr (car q))) (< (car (car p)) (car (car q))))
                      (T (> (cadr (car p)) (cadr (car q))))))))
  (if (vl-some '(lambda (a) (equal (car (car a)) "x")) mains)
    (setq warn (cons "Khong co khung be tong: khong phan duoc thep chu tren/duoi, coi nhu khong mong" warn)))
  (if (and (null mains) labs) (setq warn (cons "Khong co nhan thep chu" warn)))
  (if l
    (progn
      (setq lbar (- l (* 2.0 cov)))
      ;; lanh to dung dai C (hinh ho): thep chu khong mong
      (setq cmode (and (equal ckey "lanhto")
                       (vl-some '(lambda (x) (and (equal (nth 7 x) k) (not (nth 8 x)))) stirs)
                       (not (vl-some '(lambda (x) (and (equal (nth 7 x) k) (nth 8 x))) stirs))))
      (if (and mains (<= lbar 0)) (setq err (cons "Chieu dai cau kien nho hon 2 lan lop bao ve" err)))
      (foreach a mains
        (if (> lbar 0)
          (progn
            (setq key (car a) zn (car key) dd (float (cadr key)) hk (tkc:hk ckey zn)
                  ne (if hk (car hk) 0) hl (if hk (cadr hk) 0.0))
            ;; kieu dai moc: 0 nhap tay, 1 nhap tay tru lop bao ve, 2 tu dong theo duong kinh, 3 theo chieu cao be tong - 2 lop bao ve
            (setq hm (if hk (caddr hk) 0))
            (cond ((= hm 2) (setq hl (float (tk:hook dd nil))))
                  ((= hm 3) (setq hl (if sh (- sh (* 2.0 cov)) 0.0)))
                  ((and (= hm 1) (> hl cov)) (setq hl (- hl cov))))
            ;; chi thanh chu duoc dai vuong (kin) bao quanh moi co moc
            (if (and (> ne 0) (not (nth 3 key))) (setq ne 0))
            (if (or (<= hl 0) (<= ne 0) cmode) (setq ne 0))
            (setq zt (cond ((= zn "t") " (tren)") ((= zn "b") " (duoi)") (T "")))
            (setq rows (append rows (list (list
              (cond ((= ne 2) (list 4 dd (tkq:rd lbar) hl hl))
                    ((= ne 1) (list 5 dd (tkq:rd lbar) hl 0.0))
                    (T (list 2 dd (tkq:rd lbar) 0.0 0.0)))
              (float (cdr a)) nil
              (strcat (itoa (cdr a)) "D" (itoa (cadr key)) zt " L=" (rtos (tkq:rd lbar) 2 0)
                      (if (> ne 0) (strcat " moc " (itoa ne) "x" (rtos hl 2 0)) ""))
              (if (equal (caddr key) "") nil (caddr key)))))))))
      (if (and mains (> nmk 0) (/= nmk (apply '+ (mapcar 'cdr mains))))
        (setq warn (cons (strcat "Nhan thep chu = " (itoa (apply '+ (mapcar 'cdr mains))) " thanh, ve " (itoa nmk) " cham trong khung be tong") warn)))
      (if (and mains best (= nmk 0))
        (setq warn (cons "Khong thay cham thep chu trong khung be tong de doi chieu" warn)))))
  ;; dai kin / giang ho: nhan co buoc a
  (setq op nil cl nil)
  (foreach x stirs
    (if (and (equal (nth 7 x) k) (nth 8 x)) (setq cl (cons x cl)))
    (if (and (equal (nth 7 x) k) (not (nth 8 x))) (setq op (cons x op))))
  (setq sp nil)
  (foreach x labs
    (setq c (nth 6 x))
    (if (> (caddr c) 0)
      (setq sp (cons (list (cadr c) (/ (float (caddr c)) (car c)) (caddr c) (car c) x) sp))))
  (setq sp (vl-sort sp '(lambda (p q) (< (cadr p) (cadr q)))))   ; buoc nho truoc
  (setq stir nil tie nil)
  (cond
    ((null sp) (if labs (setq warn (cons "Khong co nhan dai (/g8a150)" warn))))
    ((= (length sp) 1)
     (if (and op (null cl)) (setq tie (car sp)) (setq stir (car sp)))
     (if (and (null cl) (null op))
       (setq warn (cons "Khong thay hinh dai trong khung, mac dinh dai kin" warn))))
    ((and (= (length sp) 2) cl op) (setq stir (car sp) tie (cadr sp)))
    (T (setq err (cons (strcat (itoa (length sp)) " nhan dai nhung hinh ve la " (itoa (length cl)) " dai kin, " (itoa (length op))
                               " dai ho: chua xac dinh duoc, can xac nhan") err))))
  (if (and l (null err))
    (progn
      (if stir
        (progn
          (setq n (tkc:ceil (/ l (cadr stir))))
          (cond
            (conc (setq b (- sw (* 2.0 cov)) h (- sh (* 2.0 cov))))
            (cl (setq b (* usc (- (nth 5 (car cl)) (nth 3 (car cl)))) h (* usc (- (nth 6 (car cl)) (nth 4 (car cl)))))
                (setq warn (cons "Khong thay khung be tong: dung kich thuoc dai da ve" warn)))
            (T (setq err (cons "Khong co khung be tong va khong co hinh dai: khong tinh duoc kich thuoc dai" err))))
          (if (and b h (or (<= b 0) (<= h 0)))
            (setq err (cons "Lop bao ve lon hon kich thuoc mat cat" err)))
          (if (and (null err) b h)
            (setq rows (append rows (list (list (list 6 (float (car stir)) (tkq:rd h) (tkq:rd b) 0.0) (float n) nil
                                                (strcat (itoa n) "D" (itoa (car stir)) "a" (rtos (caddr stir) 2 0) " dai kin " (rtos (tkq:rd b) 2 0) "x" (rtos (tkq:rd h) 2 0))
                                                (if bub (cdr (assoc (nth 4 stir) bub))))))))))
      (if (and tie (null err))
        (progn
          (setq n (tkc:ceil (/ l (cadr tie))))
          (setq tl nil)
          (if (and op conc)
            (progn
              (setq tl (if (>= (- (nth 5 (car op)) (nth 3 (car op))) (- (nth 6 (car op)) (nth 4 (car op)))) w hh))
              (setq tl (- tl (* 2.0 cov))))
            (if op
              (progn
                (setq tl (* usc (max (- (nth 5 (car op)) (nth 3 (car op))) (- (nth 6 (car op)) (nth 4 (car op))))))
                (setq warn (cons "Khong thay khung be tong: giang lay theo hinh ve" warn)))
              (if conc
                (progn (setq tl (- (min w hh) (* 2.0 cov)))
                       (setq warn (cons "Khong thay hinh giang: lay theo canh nho khung be tong" warn))))))
          (if (and tl (> tl 0))
            (setq rows (append rows (list (list (list 3 (float (car tie)) (tkq:rd tl) 0.0 0.0) (float n) nil
                                                (strcat (itoa n) "D" (itoa (car tie)) "a" (rtos (caddr tie) 2 0) " giang L=" (rtos (tkq:rd tl) 2 0))
                                                (if bub (cdr (assoc (nth 4 tie) bub)))))))
            (setq err (cons "Khong tinh duoc chieu dai giang" err)))))))
  (if (and bub rows (vl-every '(lambda (r) (nth 4 r)) rows))
    (setq rows (vl-sort rows '(lambda (p q) (tkc:mk-lt (nth 4 p) (nth 4 q))))))
  (list (cons "name" name) (cons "e" (car tt)) (cons "pos" (list (nth 2 tt) (nth 3 tt)))
        (cons "l" l) (cons "sl" sl) (cons "rows" (if err nil rows))
        (cons "err" (reverse err)) (cons "warn" (reverse warn)) (cons "k" k))
)

;; quet vung -> (members . problems) ; probs = (thong-bao ename)


;; khung chu nhat be tong tu cac LINE (p1 p2): lay cap duong ngang rong nhat va cung nhip, bo qua duong keo dai (tuong tren, duong dim)
(defun tkc:line-box (ls / hs w best a b ys x1 y1 x2 y2 allx ally)
  (foreach l ls
    (setq x1 (car (car l)) y1 (cadr (car l)) x2 (car (cadr l)) y2 (cadr (cadr l)))
    (setq allx (append allx (list x1 x2)) ally (append ally (list y1 y2)))
    (if (and (< (abs (- y1 y2)) 0.5) (> (abs (- x1 x2)) 5.0))
      (setq hs (cons (list (min x1 x2) (max x1 x2) y1) hs))))
  (if hs
    (progn
      (setq best (car hs))
      (foreach h hs (if (> (- (cadr h) (car h)) (- (cadr best) (car best))) (setq best h)))
      (setq w (- (cadr best) (car best)))
      (foreach h hs
        (if (and (< (abs (- (car h) (car best))) (* 0.05 w)) (< (abs (- (cadr h) (cadr best))) (* 0.05 w)))
          (setq ys (cons (caddr h) ys))))
      (if (> (length ys) 1)
        (list (car best) (apply 'min ys) (cadr best) (apply 'max ys))
        (list (apply 'min allx) (apply 'min ally) (apply 'max allx) (apply 'max ally))))
    (if allx (list (apply 'min allx) (apply 'min ally) (apply 'max allx) (apply 'max ally))))
)

;; chon moi doi tuong nam hoan toan trong cua so (khong phu thuoc khung nhin hien tai)
(defun tkc:ssx (p1 p2 / all i e bb x1 y1 x2 y2 r ed)
  (setq x1 (min (car p1) (car p2)) x2 (max (car p1) (car p2)) y1 (min (cadr p1) (cadr p2)) y2 (max (cadr p1) (cadr p2)))
  (setq all (ssget "_X" '((0 . "TEXT,MTEXT,LWPOLYLINE,POLYLINE,CIRCLE,INSERT,POINT,ARC,SOLID,LINE,DIMENSION"))))
  (if all
    (progn
      (setq i 0 r (ssadd))
      (repeat (sslength all)
        (setq e (ssname all i) i (1+ i))
        (setq bb (tkq:bb e))
        (if (null bb)
          (progn (setq ed (cdr (assoc 10 (entget e)))) (if ed (setq bb (list (car ed) (cadr ed) (car ed) (cadr ed))))))
        (if (and bb (>= (car bb) x1) (<= (caddr bb) x2) (>= (cadr bb) y1) (<= (cadddr bb) y2))
          (ssadd e r)))
      (if (> (sslength r) 0) r)))
)

(defun tkc:scan (p1 p2 / ss r txts concs stirs mks x u nm tl titles prs i k dx lo mem mems probs raw gm bad idx lns bx o hd bb raw2 v sc1)
  (setq ss (tkc:ssx p1 p2))
  (if (null ss)
    (list nil (list (list "Khong co doi tuong nao trong vung chon" nil)))
    (progn
      (setq r (tkc:collect ss) txts (nth 0 r) concs (nth 1 r) stirs (nth 2 r) mks (nth 3 r) lns (nth 4 r))
      ;; phan loai chu
      (foreach x txts
        (setq u (cadr x))
        (cond
          ((setq nm (tkc:title-info u))
           (setq titles (cons (list (car x) (car nm) (caddr x) (cadddr x) 1500.0 (cdr nm)) titles))
           (setq raw (cons (append x (list "title" (car nm))) raw)))
          ((setq nm (tkc:lsl u)) (setq raw (cons (append x (list "lsl" nm)) raw)))
          ((setq nm (tkc:parse1 u)) (setq raw (cons (append x (list "spec" nm)) raw)))
          ((tkc:bubble u) (setq raw (cons (append x (list "num" u)) raw)))
          ((tkc:phi-like u) (setq raw (cons (append x (list "bad" u)) raw)))))
      (setq titles (reverse titles) raw (reverse raw))
      ;; ten khong co so (vd "GT"): chi nhan khi chu cao bang cac ten co so (tranh nhan nham so hieu trong vong tron)
      (setq hd (apply 'max (cons 0.0 (mapcar '(lambda (tt) (if (vl-some '(lambda (ch) (wcmatch (chr ch) "#")) (vl-string->list (cadr tt)))
                                                          (cdr (assoc (car tt) *tkc-th*)) 0.0)) titles))))
      (if (> hd 0.0)
        (setq titles (vl-remove-if '(lambda (tt) (and (not (vl-some '(lambda (ch) (wcmatch (chr ch) "#")) (vl-string->list (cadr tt))))
                                                       (< (cdr (assoc (car tt) *tkc-th*)) (* 0.8 hd)))) titles)))
      ;; sap xep tieu de, tinh be rong vung: nua khoang cach toi tieu de cung hang gan nhat
      (setq titles (mapcar
                     '(lambda (tt / best)
                        (foreach o titles
                          (if (and (not (eq o tt)) (< (abs (- (cadddr o) (cadddr tt))) 1500.0)
                                   (or (null best) (< (abs (- (caddr o) (caddr tt))) best)))
                            (setq best (abs (- (caddr o) (caddr tt))))))
                        (list (car tt) (cadr tt) (caddr tt) (cadddr tt) (if best (min 1500.0 (* 0.5 best)) 1500.0) (nth 5 tt)))
                     titles))
      ;; ti le ve tung chi tiet: lay tu cac dim thuoc cau kien (gan nhat)
      (setq *tkc-scl* nil)
      (foreach d *tkc-dm*
        (setq o (tkc:owner (car d) (cadr d) titles -20.0 *tkc-rr* nil))
        (if o (setq *tkc-scl* (cons (cons o (caddr d)) *tkc-scl*))))
      (setq raw2 nil k 0)
      (repeat (length titles)
        (setq v (vl-sort (mapcar 'cdr (vl-remove-if-not '(lambda (x) (= (car x) k)) *tkc-scl*)) '<))
        (setq sc1 (if v (nth (/ (length v) 2) v) 1.0))
        (setq sc1 (cond ((vl-some '(lambda (q) (if (< (abs (- sc1 q)) (* 0.03 q)) q)) '(1.0 0.5 0.25 0.2 0.1 2.0 0.05)))
                        (1.0)))
        (setq raw2 (cons (cons k sc1) raw2) k (1+ k)))
      (setq *tkc-scl* raw2)
      ;; gan chu / hinh cho cau kien (cuoi moi phan tu them chi so cau kien)
      (setq txts nil)
      (foreach x raw
        (setq idx
          (cond
            ((equal (nth 4 x) "title")
             (vl-some '(lambda (tt) (if (eq (car tt) (car x)) (vl-position tt titles))) titles))
            ((equal (nth 4 x) "lsl") (tkc:owner (nth 2 x) (nth 3 x) titles -900.0 0.0 nil))
            (T (tkc:owner (nth 2 x) (nth 3 x) titles -20.0 *tkc-rr* nil))))
        ;; dang: (e str cx cy idx kind data)
        (setq txts (cons (list (nth 0 x) (nth 1 x) (nth 2 x) (nth 3 x) idx (nth 4 x) (nth 5 x)) txts)))
      (setq txts (reverse txts))
      (setq concs (mapcar '(lambda (c) (append c (list (tkc:owner (nth 1 c) (nth 2 c) titles -20.0 *tkc-rr* nil)))) concs))
      ;; khung be tong ve bang LINE (vd lanh to): gop cac duong theo cau kien neu chua co khung kin
      (foreach x lns
        (setq o (tkc:owner (* 0.5 (+ (car (cadr x)) (car (caddr x)))) (* 0.5 (+ (cadr (cadr x)) (cadr (caddr x)))) titles -20.0 *tkc-rr* nil))
        (if (and o (not (vl-some '(lambda (c) (equal (nth 7 c) o)) concs)))
          (if (assoc o prs)
            (setq prs (subst (cons o (cons (cdr x) (cdr (assoc o prs)))) (assoc o prs) prs))
            (setq prs (cons (list o (cdr x)) prs)))))
      (foreach bx prs
        (setq bb (tkc:line-box (cdr bx)))
        (if bb
          (setq concs (append concs (list (list nil (* 0.5 (+ (car bb) (caddr bb))) (* 0.5 (+ (cadr bb) (cadddr bb)))
                                                (car bb) (cadr bb) (caddr bb) (cadddr bb) (car bx)))))))
      (setq stirs (mapcar '(lambda (c / o) (setq o (tkc:owner (nth 1 c) (nth 2 c) titles -20.0 *tkc-rr* nil))
                             (append (reverse (cdr (reverse c))) (list o) (list (last c)))) stirs))
      (setq mks (mapcar '(lambda (m) (append m (list (tkc:owner (nth 1 m) (nth 2 m) titles -20.0 *tkc-rr* nil)))) mks))
      ;; tiet dien quanh dai kin cho khung be tong ve bang LINE
      (setq concs (mapcar
                    '(lambda (c / st ar best a1 sb)
                       (if (and (null (car c)) (assoc (nth 7 c) prs))
                         (progn
                           (foreach st stirs
                             (if (and (equal (nth 7 st) (nth 7 c)) (nth 8 st))
                               (progn (setq a1 (* (- (nth 5 st) (nth 3 st)) (- (nth 6 st) (nth 4 st))))
                                      (if (or (null best) (> a1 ar)) (setq best st ar a1)))))
                           (setq sb (if best (tkc:sec-box (cdr (assoc (nth 7 c) prs)) best)))
                           (append c (list sb)))
                         c))
                    concs))
      ;; nhan thep: gan theo khoang cach den khung be tong cua tung cau kien (khong phai den ten)
      (setq txts
        (mapcar
          '(lambda (x / best bd i d bx dx dy)
             (if (member (nth 5 x) '("spec" "bad" "num"))
               (progn
                 (setq i 0 best nil bd nil)
                 (foreach tt titles
                   (setq bx (vl-some '(lambda (c) (if (equal (nth 7 c) i) c)) concs))
                   (if bx
                     (setq dx (max 0.0 (- (nth 3 bx) (nth 2 x)) (- (nth 2 x) (nth 5 bx)))
                           dy (max 0.0 (- (nth 4 bx) (nth 3 x)) (- (nth 3 x) (nth 6 bx)))
                           d (sqrt (+ (* dx dx) (* dy dy))))
                     (setq d (+ 3000.0 (distance (list (nth 2 x) (nth 3 x)) (list (nth 2 tt) (nth 3 tt))))))
                   (if (and (or (null bd) (< d bd)) (< d (+ 3000.0 *tkc-rr*)))
                     (setq best i bd d))
                   (setq i (1+ i)))
                 (if best
                   (list (nth 0 x) (nth 1 x) (nth 2 x) (nth 3 x) best (nth 5 x) (nth 6 x))
                   x))
               x))
          txts))
      (setq *tkc-ctx* (list titles txts concs stirs mks))
      ;; cau kien
      (setq k 0)
      (foreach tt titles
        (setq mems (cons (tkc:mk k *tkc-ctx* nil) mems) k (1+ k)))
      (setq mems (reverse mems))
      ;; doi tuong khong thuoc cau kien nao
      (foreach x txts
        (if (and (null (nth 4 x)) (member (nth 5 x) '("spec" "bad" "lsl")))
          (setq probs (cons (list (strcat "Chu \"" (cadr x) "\" (" (if (equal (nth 5 x) "bad") "nhan thep sai dinh dang" "khong thuoc cau kien nao") ")") (car x)) probs)))
        (if (and (nth 4 x) (equal (nth 5 x) "bad"))
          (setq probs (cons (list (strcat "Nhan thep sai dinh dang: \"" (cadr x) "\" (" (cadr (nth (nth 4 x) titles)) ")") (car x)) probs))))
      (list mems (reverse probs))
    ))
)

;; ---------------------------------------------------------------------------
;; Hop thoai: lop bao ve + nhan dang (DCL tu sinh) ; du phong dong lenh
;; ---------------------------------------------------------------------------
(defun tkc:dcl-write (fn / f it)
  (if (setq f (tkq:fopen fn))
    (progn
      (foreach l
        '("tkc_ui : dialog {"
          "  label = \"TKQCK - Qu\\U+00E9t c\\U+1EA5u ki\\U+1EC7n \\U+0111\\U+00E3 v\\U+1EBD (gi\\U+1EB1ng m\\U+00F3ng, gi\\U+1EB1ng t\\U+01B0\\U+1EDDng)\";"
          "  : text { label = \"Ki\\U+1EC3m tra l\\U+1EDBp b\\U+1EA3o v\\U+1EC7 tr\\U+01B0\\U+1EDBc khi th\\U+1ED1ng k\\U+00EA (mm, t\\U+00EDnh t\\U+1EEB m\\U+00E9p b\\U+00EA t\\U+00F4ng \\U+0111\\U+1EBFn m\\U+00E9p c\\U+1ED1t th\\U+00E9p)\"; }"
          "  : boxed_column {"
          "    label = \"C\\U+1EA5u ki\\U+1EC7n: l\\U+1EDBp b\\U+1EA3o v\\U+1EC7 (mm) v\\U+00E0 ti\\U+1EC1n t\\U+1ED1 t\\U+00EAn (c\\U+00E1ch nhau d\\U+1EA5u ph\\U+1EA9y)\";")
        (tkq:wl l f))
      (foreach it *tkc-cov-items*
        (tkq:wl (strcat "    : row { : text { label = \"" (cadr it) (if (member (car it) *tkc-impl*) "" " (ch\\U+01B0a qu\\U+00E9t)") "\"; width = 26; } : edit_box { label = \"\"; key = \"cv_" (car it) "\"; edit_width = 6; } : edit_box { label = \"\"; key = \"pf_" (car it) "\"; edit_width = 12; } }") f))
      (foreach l
        '("  }"
          "  : boxed_column {"
          "    label = \"M\\U+00F3c th\\U+00E9p ch\\U+1EE7 theo t\\U+1EEBng lo\\U+1EA1i (0 = th\\U+1EB3ng; 'tr\\U+1EEB BV' = d\\U+00E0i m\\U+00F3c tr\\U+1EEB l\\U+1EDBp b\\U+1EA3o v\\U+1EC7)\";")
        (tkq:wl l f))
      (foreach it *tkc-cov-items*
        (if (member (car it) *tkc-impl*)
          (foreach z '("t" "b")
            (tkq:wl (strcat "    : row { : text { label = \"" (cadr it) (if (= z "t") " - l\\U+1EDBp tr\\U+00EAn" " - l\\U+1EDBp d\\U+01B0\\U+1EDBi") "\"; width = 26; } : popup_list { label = \"\"; key = \"hk_" (car it) "_" z "_n\"; edit_width = 11; } : edit_box { label = \"d\\U+00E0i (0=t\\U+1EF1 \\U+0111\\U+1ED9ng)\"; key = \"hk_" (car it) "_" z "_l\"; edit_width = 6; } : popup_list { label = \"\"; key = \"hk_" (car it) "_" z "_c\"; edit_width = 24; } }") f))))
      (foreach l
        '("  }"
          "  : boxed_column {"
          "    label = \"Nh\\U+1EADn di\\U+1EC7n\";"
          "    : toggle { label = \"T\\U+1EF1 nh\\U+1EADn di\\U+1EC7n n\\U+00E9t (khung b\\U+00EA t\\U+00F4ng, th\\U+00E9p ch\\U+1EE7, \\U+0111ai) theo t\\U+00EAn layer v\\U+00E0 h\\U+00ECnh d\\U+1EA1ng, kh\\U+00F4ng c\\U+1EA7n ch\\U+1ECDn layer\"; key = \"auto\"; }"
          "    : edit_box { label = \"H\\U+1EC7 s\\U+1ED1 \\U+0111\\U+01A1n v\\U+1ECB b\\U+1EA3n v\\U+1EBD -> mm (1 = v\\U+1EBD theo mm th\\U+1EADt)\"; key = \"usc\"; edit_width = 8; }"
          "  }"
          "  : row {"
          "    : button { key = \"lay\"; label = \"Layer / Style...\"; fixed_width = true; width = 18; }"
          "    : button { key = \"tbl\"; label = \"Thi\\U+1EBFt l\\U+1EADp b\\U+1EA3ng...\"; fixed_width = true; width = 18; }"
          "  }"
          "  : row {"
          "    : button { key = \"accept\"; label = \"Qu\\U+00E9t\"; is_default = true; fixed_width = true; width = 14; }"
          "    : button { key = \"cancel\"; label = \"H\\U+1EE7y b\\U+1ECF\"; is_cancel = true; fixed_width = true; width = 14; }"
          "  }"
          "  : text { key = \"error\"; width = 64; }"
          "}")
        (tkq:wl l f))
      (close f)
      T))
)

(defun tkc:ui-init ( / it z k)
  (tkq:st "error" "")
  (foreach it *tkc-cov-items* (set_tile (strcat "cv_" (car it)) (rtos (tkc:cov (car it)) 2 1)))
  (foreach it *tkc-cov-items*
    (if (member (car it) *tkc-impl*)
      (foreach z '("t" "b")
        (setq k (strcat "hk_" (car it) "_" z))
        (start_list (strcat k "_n"))
        (add_list "Kh\\U+00F4ng m\\U+00F3c") (add_list "1 \\U+0111\\U+1EA7u m\\U+00F3c") (add_list "2 \\U+0111\\U+1EA7u m\\U+00F3c")
        (end_list)
        (start_list (strcat k "_c"))
        (add_list "D\\U+00E0i theo \\U+00F4 nh\\U+1EADp") (add_list "\\U+00D4 nh\\U+1EADp tr\\U+1EEB l\\U+1EDBp BV") (add_list "T\\U+1EF1 \\U+0111\\U+1ED9ng theo \\U+00D8") (add_list "Cao BT - 2 l\\U+1EDBp BV")
        (end_list)
        (set_tile (strcat k "_n") (itoa (car (tkc:hk (car it) z))))
        (set_tile (strcat k "_l") (rtos (cadr (tkc:hk (car it) z)) 2 1))
        (set_tile (strcat k "_c") (itoa (caddr (tkc:hk (car it) z)))))))
  (foreach it *tkc-cov-items* (set_tile (strcat "pf_" (car it)) (tkc:pf (car it))))
  (set_tile "auto" (if *tkc-auto* "1" "0"))
  (set_tile "usc" (rtos *tkc-usc* 2 4))
)

;; doc o nhap ; T neu hop le
(defun tkc:ui-read ( / it v x bad cov s z hks pf k h)
  (setq cov nil)
  (foreach it *tkc-cov-items*
    (if (member (car it) *tkc-impl*)
      (foreach z '("t" "b")
        (setq k (strcat "hk_" (car it) "_" z))
        (setq x (tk:num (get_tile (strcat k "_l"))))
        (if (or (null x) (< x 0) (> x 2000))
          (setq bad "D\\U+00E0i m\\U+00F3c kh\\U+00F4ng h\\U+1EE3p l\\U+1EC7 (0..2000).")
          (setq hks (cons (list (car it) z (atoi (get_tile (strcat k "_n"))) x (atoi (get_tile (strcat k "_c")))) hks))))))
  (foreach it *tkc-cov-items*
    (setq v (get_tile (strcat "cv_" (car it))) x (tk:num v))
    (cond
      (bad nil)
      ((or (null x) (< x 0) (> x 200)) (setq bad (strcat "L\\U+1EDBp b\\U+1EA3o v\\U+1EC7 kh\\U+00F4ng h\\U+1EE3p l\\U+1EC7: " (cadr it))))
      (T (setq cov (cons (cons (car it) x) cov)))))
  (foreach it *tkc-cov-items*
    (setq pf (cons (cons (car it) (strcase (vl-string-trim " " (get_tile (strcat "pf_" (car it)))))) pf)))
  (setq x (tk:num (get_tile "usc")))
  (cond
    (bad nil)
    ((not (vl-some '(lambda (k) (/= (cdr (assoc k pf)) "")) *tkc-impl*)) (setq bad "C\\U+1EA7n nh\\U+1EADp \\U+00EDt nh\\U+1EA5t m\\U+1ED9t ti\\U+1EC1n t\\U+1ED1 cho lo\\U+1EA1i c\\U+1EA5u ki\\U+1EC7n \\U+0111\\U+00E3 h\\U+1ED7 tr\\U+1EE3."))
    ((or (null x) (<= x 0)) (setq bad "H\\U+1EC7 s\\U+1ED1 \\U+0111\\U+01A1n v\\U+1ECB ph\\U+1EA3i > 0.")))
  (if bad
    (progn (tkq:st "error" bad) nil)
    (progn (setq *tkc-cov* (reverse cov) *tkc-pf* (reverse pf) *tkc-auto* (= (get_tile "auto") "1") *tkc-usc* x) (foreach h hks (tkc:hk-set (car h) (cadr h) (caddr h) (cadddr h) (nth 4 h))) (tkc:cfg-save) T))
)

(defun tkc:ui-ok () (if (tkc:ui-read) (done_dialog 1)))

(defun tkc:cmd-ui ( / it s x z h)
  (princ "\nLop bao ve (mm) - Enter = giu gia tri hien tai:")
  (foreach it *tkc-cov-items*
    (setq s (getreal (strcat "\n  " (tkq:u (cadr it)) " <" (rtos (tkc:cov (car it)) 2 1) ">: ")))
    (if (and s (>= s 0))
      (setq *tkc-cov* (subst (cons (car it) s) (assoc (car it) *tkc-cov*) *tkc-cov*))))
  (foreach it *tkc-cov-items*
    (if (member (car it) *tkc-impl*)
      (foreach z '("t" "b")
        (setq s (getint (strcat "\n" (tkq:u (cadr it)) ", thep chu lop " (if (= z "t") "tren" "duoi") ": so dau mong 0/1/2 <" (itoa (car (tkc:hk (car it) z))) ">: ")))
        (if (and s (<= 0 s 2)) (tkc:hk-set (car it) z s (cadr (tkc:hk (car it) z)) (caddr (tkc:hk (car it) z))))
        (setq s (getreal (strcat "\n  Dai mong (mm) <" (rtos (cadr (tkc:hk (car it) z)) 2 1) ">: ")))
        (if (and s (>= s 0)) (tkc:hk-set (car it) z (car (tkc:hk (car it) z)) s (caddr (tkc:hk (car it) z)))))))
  (foreach it *tkc-cov-items*
    (setq s (getstring T (strcat "\nTien to ten " (tkq:u (cadr it)) " <" (tkc:pf (car it)) "> (. = xoa): ")))
    (cond ((= s ".") (setq *tkc-pf* (subst (cons (car it) "") (assoc (car it) *tkc-pf*) *tkc-pf*)))
          ((/= s "") (setq *tkc-pf* (subst (cons (car it) (strcase s)) (assoc (car it) *tkc-pf*) *tkc-pf*)))))
  (setq s (getreal (strcat "\nHe so don vi ban ve -> mm <" (rtos *tkc-usc* 2 4) ">: ")))
  (if (and s (> s 0)) (setq *tkc-usc* s))
  (tkc:cfg-save)
  T
)

(defun tkc:ui ( / fn id st go old)
  (tkc:cfg-load)
  (setq fn (tkq:tmp "tkc_ui.dcl") go T st 0)
  (if (and (tkc:dcl-write fn) (> (setq id (load_dialog fn)) 0))
    (progn
      (while go
        (if (new_dialog "tkc_ui" id)
          (progn
            (tkc:ui-init)
            (action_tile "accept" "(tkc:ui-ok)")
            (action_tile "lay" "(if (tkc:ui-read) (done_dialog 2))")
            (action_tile "tbl" "(if (tkc:ui-read) (done_dialog 3))")
            (action_tile "cancel" "(done_dialog 0)")
            (setq st (start_dialog))
            (cond
              ((= st 2) (setq old *error*) (c:TKLAYER) (setq *error* old))
              ((= st 3) (tkq:dialog 1))
              (T (setq go nil))))
          (setq go nil st 0)))
      (unload_dialog id)
      (vl-file-delete fn)
      (= st 1))
    (progn
      (if fn (vl-file-delete fn))
      (princ "\nKhong mo duoc hop thoai, chuyen sang nhap tren dong lenh.")
      (tkc:cmd-ui)))
)

;; ---------------------------------------------------------------------------
;; Bao cao / xac nhan / zoom
;; ---------------------------------------------------------------------------
(defun tkc:nat-key (nm / u i)
  (setq u (strcase nm) i (strlen u))
  (while (and (> i 0) (wcmatch (substr u i 1) "#")) (setq i (1- i)))
  (cons (substr u 1 i) (atoi (substr u (1+ i))))
)

(defun tkc:nat-lt (a b / ka kb)
  (setq ka (tkc:nat-key a) kb (tkc:nat-key b))
  (if (= (car ka) (car kb)) (< (cdr ka) (cdr kb)) (< (car ka) (car kb)))
)

(defun tkc:view-save () (list (getvar "VIEWCTR") (getvar "VIEWSIZE")))

(defun tkc:view-restore (v)
  (if v
    (vl-catch-all-apply
      '(lambda ()
         (vla-zoomcenter (vlax-get-acad-object)
                         (vlax-3d-point (car (car v)) (cadr (car v)) 0.0) (cadr v)))))
)

(defun tkc:zoom-e (e pad / bb)
  (if (and e (setq bb (tkq:bb e)))
    (progn
      (vl-catch-all-apply
        '(lambda ()
           (vla-zoomwindow (vlax-get-acad-object)
                           (vlax-3d-point (- (car bb) pad) (- (cadr bb) pad) 0.0)
                           (vlax-3d-point (+ (caddr bb) pad) (+ (cadddr bb) (* 3.0 pad)) 0.0))))
      (vl-catch-all-apply 'redraw (list e 3))))
)

(defun tkc:unhi (e) (if e (vl-catch-all-apply 'redraw (list e 4))))

(defun tkc:mval (mb k) (cdr (assoc k mb)))

;; danh sach van de: ((thong-bao ename) ...) tu cau kien + doi tuong roi
(defun tkc:all-probs (mems extra / r mb)
  (foreach mb mems
    (foreach m (tkc:mval mb "err")
      (setq r (cons (list (strcat (tkc:mval mb "name") ": " m " [BO QUA]") (tkc:mval mb "e")) r)))
    (foreach m (tkc:mval mb "warn")
      (setq r (cons (list (strcat (tkc:mval mb "name") ": " m " [CANH BAO]") (tkc:mval mb "e")) r))))
  (append (reverse r) extra)
)

(defun tkc:print-rep (mems probs / mb i r)
  (princ "\n--- NHAN DIEN DUOC ---")
  (princ "\n  Ten      l(mm)   SL   Thep")
  (foreach mb mems
    (if (null (tkc:mval mb "err"))
      (progn
        (princ (strcat "\n  " (tkc:mval mb "name") "   " (rtos (tkc:mval mb "l") 2 0) "   " (rtos (tkc:mval mb "sl") 2 0)))
        (foreach r (tkc:mval mb "rows") (princ (strcat "\n      - " (nth 3 r)))))))
  (if probs
    (progn
      (princ "\n--- BI BO QUA / CANH BAO ---")
      (setq i 0)
      (foreach r probs
        (setq i (1+ i))
        (princ (strcat "\n  [" (itoa i) "] " (car r))))))
  (princ)
)

;; nhap tay l, sl cho cau kien thieu
(defun tkc:fix-lsl (mems / bad nm mb l sl k res)
  (setq bad (vl-remove-if-not '(lambda (m) (vl-some '(lambda (s) (vl-string-search "Thieu dong" s)) (tkc:mval m "err"))) mems))
  (if (null bad)
    (progn (princ "\nKhong co cau kien nao thieu (l; sl).") mems)
    (progn
      (foreach mb bad
        (tkc:zoom-e (tkc:mval mb "e") 1200.0)
        (setq l (getreal (strcat "\n" (tkc:mval mb "name") " - chieu dai l (mm), Enter = bo qua: ")))
        (if l
          (progn
            (initget 7)
            (setq sl (getint (strcat "\n" (tkc:mval mb "name") " - so luong sl: ")))
            (setq k (tkc:mval mb "k"))
            (setq mems (subst (tkc:mk k *tkc-ctx* (cons l (float sl))) mb mems))))
        (tkc:unhi (tkc:mval mb "e")))
      mems))
)

;; xu ly ten trung: tra ve danh sach da loai/gop
(defun tkc:dedup (mems / res mb nm same s a)
  (foreach mb mems
    (setq nm (strcase (tkc:mval mb "name")))
    (if (and (null (tkc:mval mb "err")) (vl-some '(lambda (x) (= (strcase (tkc:mval x "name")) nm)) res))
      (progn
        (setq a (vl-some '(lambda (x) (if (= (strcase (tkc:mval x "name")) nm) x)) res))
        (setq same (and (equal (tkc:mval a "l") (tkc:mval mb "l"))
                        (equal (mapcar 'car (tkc:mval a "rows")) (mapcar 'car (tkc:mval mb "rows")))
                        (equal (mapcar 'cadr (tkc:mval a "rows")) (mapcar 'cadr (tkc:mval mb "rows")))))
        (princ (strcat "\nTrung ten " (tkc:mval mb "name") ": " (if same "cung du lieu" "KHAC du lieu") "."))
        (tkc:zoom-e (tkc:mval mb "e") 1200.0)
        (initget "Giu Cong Bo")
        (setq s (getkword "\n  [Giu 1 cai/Cong so luong/Bo ca hai] <Giu>: "))
        (tkc:unhi (tkc:mval mb "e"))
        (cond
          ((= s "Cong")
           (setq res (subst (cons (cons "sl" (+ (tkc:mval a "sl") (tkc:mval mb "sl"))) (vl-remove (assoc "sl" a) a)) a res)))
          ((= s "Bo") (setq res (vl-remove a res)))))
      (setq res (append res (list mb)))))
  res
)

;; ---------------------------------------------------------------------------
;; Ve bang (dung tkq:table: cung dinh dang TKSANTHANG)
;; ---------------------------------------------------------------------------
(defun tkc:build (mems p0 / rows nms sc maxr rs cur m p j id e0 reg k nmx tenold need)
  (setq sc (/ *tkq-tl* 50.0) reg 0)
  (foreach mb mems
    (if (and (null (tkc:mval mb "err")) (tkc:mval mb "rows"))
      (progn
        (setq reg (1+ reg) k 0)
        (setq nms (append nms (list (cons (tkc:mval mb "name") (tkc:mval mb "sl")))))
        (foreach r (tkc:mval mb "rows")
          (setq k (1+ k))
          (setq rows (append rows (list (list (car r) (if (nth 4 r) (nth 4 r) (itoa k)) (cadr r) (* (cadr r) (tkc:mval mb "sl")) reg (caddr r)))))))))
  (foreach r rows
    (if (not (member (strcat "TK_" (itoa (car (car r)))) need)) (setq need (cons (strcat "TK_" (itoa (car (car r)))) need))))
  (if (and rows (tkq:fc-ensure need))
    (progn
      (setq maxr (if (and (= *tkq-split* 1) (> *tkq-maxr* 0)) *tkq-maxr* 1000000))
      (setq tenold *tkq-ten* *tkq-ten* "B\\U+1EA2NG TH\\U+1ED0NG K\\U+00CA TH\\U+00C9P")
      (setq rs rows j 0)
      (while rs
        (setq cur nil m 0)
        (while (and rs (< m maxr))
          (setq cur (cons (car rs) cur) rs (cdr rs) m (1+ m)))
        (setq cur (reverse cur))
        (setq p (list (+ (car p0) (* j 8650.0 sc)) (cadr p0) 0.0))
        (setq id (strcat "T" (rtos (getvar "DATE") 2 6) "_" (itoa j)))
        (setq e0 (entlast))
        (setq *tkc-h6act* *tkc-h6*)
        (tkq:table p cur sc (tkq:segs1 cur nms))
        (setq *tkc-h6act* nil)
        (tkq:tag e0 id)
        (setq j (1+ j)))
      (setq *tkq-ten* tenold)
      (princ (strcat "\nDa tao " (itoa j) " bang, " (itoa (length rows)) " dong, " (itoa reg) " cau kien."))
      (if (> *tk-over* 0)
        (princ (strcat "\n** Co " (itoa *tk-over*) " thanh dai hon 11.7m nhung chua dat chieu dai noi. Dung lenh CDNT.")))
      T))
)

;; ---------------------------------------------------------------------------
;; LENH TKQCK
;; ---------------------------------------------------------------------------
(defun tkc:lyr-str (role / r)
  (foreach x (reverse *tkc-lyr*) (if (equal (car x) role) (setq r (strcat (if r (strcat r ", ") "") (cdr x)))))
  (if r r "(khong co)")
)

(defun tkc:role-miss ( / c r)
  (setq c *tkc-ctx*)
  (if (null (nth 0 c)) (setq r (cons "ten cau kien (sai tien to hoac khong co chu)" r)))
  (if (null (nth 2 c)) (setq r (cons "khung be tong (layer chua bo/betong, vd G-Bo2, tt-bo2)" r)))
  (if (null (nth 4 c)) (setq r (cons "cham thep chu (layer chua steel1/thep, vd G-Steel1)" r)))
  (if (null (nth 3 c)) (setq r (cons "dai/giang (layer chua steel2/dai, vd G-Steel2)" r)))
  (reverse r)
)

(defun c:TKQCK ( / old p1 p2 res mems probs s n v1 sel p0 e again miss nscan stop amems aprobs)
  (setq old *error*)
  (setq *tk-old-err* *error* *error* tk:err)
  (setq *tk-over* 0 *tk-step* "thiet lap")
  (if (tkc:ui)
    (progn
      (setq *tk-step* "quet cau kien")
      (setq v1 (tkc:view-save) nscan 0 stop nil amems nil aprobs nil)
      (if (/= (getvar "WORLDUCS") 1) (princ "\nLuu y: UCS hien hanh khong phai WCS, nen chuyen ve WCS (UCS W) truoc khi quet."))
      (while (not stop)
        (initget (if (> nscan 0) 0 1))
        (setq p1 (getpoint (if (> nscan 0)
                             "\nChon goc 1 cua vung quet tiep theo (Enter = xong, ra bang thong ke): "
                             "\nChon goc 1 cua vung chua cac chi tiet cau kien: ")))
        (if (null p1)
          (setq stop T)
          (progn
            (initget 1)
            (setq p2 (getcorner p1 "\nChon goc doi dien: "))
            (setq again T)
            (while again
              (setq again nil res (tkc:scan p1 p2) mems (car res) probs (cadr res))
              (if (and *tkc-ctx* (setq miss (tkc:role-miss)))
                (progn
                  (princ "\nKhong tu nhan duoc trong vung quet: ")
                  (foreach m miss (princ (strcat "\n  - " m)))
                  (princ "\nNeu ten layer khac quy uoc, chon layer thu cong (tat tu nhan dien).")
                  (initget "Co Khong")
                  (setq s (getkword "\nMo bang chon layer thu cong? [Co/Khong] <Co>: "))
                  (if (or (null s) (= s "Co"))
                    (progn (setq *tkc-auto* nil s *error* *error* old) (c:TKLAYER) (setq *error* s again T))))
                (princ (strcat "\nTu nhan dien layer: chu=" (tkc:lyr-str "t") " | khung be tong=" (tkc:lyr-str "b")
                               " | thep chu=" (tkc:lyr-str "m") " | dai=" (tkc:lyr-str "d")))))
            (setq amems (append amems mems) aprobs (append aprobs probs) nscan (1+ nscan))
            (princ (strcat "\nVung " (itoa nscan) ": " (itoa (length mems)) " cau kien. Tong cong da quet " (itoa (length amems)) " cau kien."))
            (if (null mems) (princ "\n(vung nay khong co cau kien: kiem tra tien to trong hop thoai)")))))
      (setq mems amems probs aprobs)
      (if (null mems)
        (progn (princ "\nKhong tim thay cau kien nao (text ten phai co tien to da nhap trong hop thoai + so, tren layer chu da chon). Kiem tra tien to va TKLAYER."))
        (progn
          (setq sel nil)
          (while (null sel)
            (setq mems (vl-sort mems '(lambda (a b) (tkc:nat-lt (tkc:mval a "name") (tkc:mval b "name")))))
            (setq n (tkc:all-probs mems probs))
            (tkc:print-rep mems n)
            (initget "Ve Zoom Nhap Huy")
            (setq s (getkword "\nXac nhan [Ve bang/Zoom loi/Nhap l-sl/Huy] <Ve>: "))
            (cond
              ((or (null s) (= s "Ve")) (setq sel 1))
              ((= s "Huy") (setq sel 2))
              ((= s "Nhap") (setq mems (tkc:fix-lsl mems)))
              ((= s "Zoom")
               (initget 6)
               (setq s (getint "\nSo thu tu loi can zoom: "))
               (if (and s (<= s (length n)))
                 (progn
                   (setq e (cadr (nth (1- s) n)))
                   (tkc:zoom-e e 1500.0)
                   (princ "\nDa zoom va highlight doi tuong. Bam Enter de quay lai danh sach.")
                   (getstring "")
                   (tkc:unhi e))))))
          (tkc:view-restore v1)
          (if (= sel 1)
            (progn
              (setq mems (tkc:dedup mems))
              (setq mems (vl-remove-if '(lambda (m) (tkc:mval m "err")) mems))
              (if (null mems)
                (princ "\nKhong con cau kien hop le de thong ke.")
                (progn
                  (initget 1)
                  (setq p0 (getpoint "\nDiem dat bang thong ke (goc tren-trai): "))
                  (if p0
                    (progn
                      (tkq:cfg-save)
                      (setq *tk-step* "tao bang")
                      (tkc:build mems (trans p0 1 0))
                      (tkq:cfg-save)))))
              )
            (princ "\nDa huy.")))))
    (princ "\nDa huy."))
  (setq *tk-step* nil)
  (setq *error* old)
  (princ)
)


;; nap lenh tat da luu
(tkq:al-load)
(tkq:al-apply)

(princ "\nTKTHEP da nap: TKS (sua thong ke), TKLENH (lenh tat), TTK (tong thong ke), CDNT (chieu dai noi).")
(princ "\n  TKSANTHANG (quet block thep san -> bang thong ke, nhieu mat bang), TKGHEPKHUNG (ghep bang vao khung), TKHELP (huong dan).")
(princ "\n  TKQCK / TKCK (quet cau kien da ve san: giang, lanh to -> bang thong ke).")
(princ)
