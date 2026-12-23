;;; =====================================================================
;;;  CHENANHGOOGLEMAP  (alias: CAM)
;;;  Chen anh ve tinh Google Map vao AutoCAD / ZWCAD (Windows)
;;;
;;;  Quy trinh:
;;;    1. Chon duong bao kin  (hoac [Ve] = ve pline, [Hcn] = ve hinh chu nhat bang 2 goc)
;;;    2. Hop thoai: he toa do, nguon anh, MUC ZOOM (do net), dinh dang, cat anh
;;;    3. Tai tile -> ghep -> chen vao ban ve:
;;;         - Tich "Tao thu muc backup anh": luu anh vao thu muc image_gmap canh file DWG
;;;         - Bo tich: NHUNG han anh vao DWG (OLE), chuyen may khong can copy kem file
;;;
;;;  Yeu cau: Windows + PowerShell (co san tu Win 7/10/11) + Internet.
;;;  Ban ve phai: da luu, UCS = World, X = Dong (E), Y = Bac (N).
;;;  Chu y: toan bo chu trong file khong dau de tuong thich moi phien ban.
;;; =====================================================================
(vl-load-com)

;;; ---------------- Gia tri mac dinh (nho trong phien lam viec) ---------
(setq gm:zmin 10 gm:zmax 21 gm:step nil)
(if (not (numberp gm:cs))    (setq gm:cs 0))       ; 0=VN2000, 1=UTM WGS84, 2=Lon/Lat
(if (not (numberp gm:cm))    (setq gm:cm 107.75))  ; kinh tuyen truc (Quang Ninh = 107.75)
(if (not (numberp gm:datum)) (setq gm:datum 1))    ; 1 = chuyen datum VN2000 -> WGS84
(if (not (numberp gm:mt))    (setq gm:mt 0))       ; nguon anh
(if (not (numberp gm:fmt))   (setq gm:fmt 0))      ; 0=JPG 1=PNG
(if (not (numberp gm:clip))  (setq gm:clip 1))     ; cat anh theo duong bao
(if (not (numberp gm:bk))    (setq gm:bk 1))       ; 1 = tao thu muc backup image_gmap, 0 = nhung anh vao DWG
(if (not (numberp gm:zoom))  (setq gm:zoom 18))
(setq gm:jpgq 90)                  ; chat luong JPG

;;; ---------------- Elip WGS84 + tham so Kruger -------------------------
(setq gm:a 6378137.0
      gm:f (/ 1.0 298.257223563)
      gm:e2 (- (* 2.0 gm:f) (* gm:f gm:f))
      gm:e (sqrt gm:e2))

;;; 7 tham so VN2000 -> WGS84 : dX dY dZ (m), rx ry rz (rad), ds (he so)
(setq gm:h7 (list -191.90441429 -39.30318279 -111.45032835
                  (* -0.00928836 4.84813681109536e-6)
                  (* 0.01975479 4.84813681109536e-6)
                  (* -0.00427372 4.84813681109536e-6)
                  0.252906278e-6))

(defun gm:init-tm (/ n n2 n3 n4)
  (setq n (/ gm:f (- 2.0 gm:f)) n2 (* n n) n3 (* n2 n) n4 (* n3 n))
  (setq gm:aa (* (/ gm:a (+ 1.0 n)) (+ 1.0 (/ n2 4.0) (/ n4 64.0))))
  (setq gm:alpha
    (list (+ (/ n 2.0) (- (/ (* 2.0 n2) 3.0)) (/ (* 5.0 n3) 16.0) (/ (* 41.0 n4) 180.0))
          (+ (/ (* 13.0 n2) 48.0) (- (/ (* 3.0 n3) 5.0)) (/ (* 557.0 n4) 1440.0))
          (+ (/ (* 61.0 n3) 240.0) (- (/ (* 103.0 n4) 140.0)))
          (/ (* 49561.0 n4) 161280.0)))
  (setq gm:beta
    (list (+ (/ n 2.0) (- (/ (* 2.0 n2) 3.0)) (/ (* 37.0 n3) 96.0) (- (/ n4 360.0)))
          (+ (/ n2 48.0) (/ n3 15.0) (- (/ (* 437.0 n4) 1440.0)))
          (+ (/ (* 17.0 n3) 480.0) (- (/ (* 37.0 n4) 840.0)))
          (/ (* 4397.0 n4) 161280.0)))
  (setq gm:delta
    (list (+ (* 2.0 n) (- (/ (* 2.0 n2) 3.0)) (- (* 2.0 n3)) (/ (* 116.0 n4) 45.0))
          (+ (/ (* 7.0 n2) 3.0) (- (/ (* 8.0 n3) 5.0)) (- (/ (* 227.0 n4) 45.0)))
          (+ (/ (* 56.0 n3) 15.0) (- (/ (* 136.0 n4) 35.0)))
          (/ (* 4279.0 n4) 630.0)))
  T)
(gm:init-tm)

;;; ---------------- Ham toan hoc co ban ---------------------------------
(defun gm:d2r (d) (* d (/ pi 180.0)))
(defun gm:r2d (r) (* r (/ 180.0 pi)))
(defun gm:sinh (x) (/ (- (exp x) (exp (- x))) 2.0))
(defun gm:cosh (x) (/ (+ (exp x) (exp (- x))) 2.0))
(defun gm:atanh (x) (* 0.5 (log (/ (+ 1.0 x) (- 1.0 x)))))
(defun gm:asin (x) (atan x (sqrt (max 0.0 (- 1.0 (* x x))))))
(defun gm:ceil (x) (if (> x (fix x)) (1+ (fix x)) (fix x)))

(defun gm:k0 () (if (= gm:cs 1) 0.9996 0.9999))

;;; ---------------- Transverse Mercator (Kruger) ------------------------
;;; (lat lon) do -> (E N)
(defun gm:tm-fwd (lat lon cm k0 e0 n0 / phi dl sp q tt xi eta sx sy j)
  (setq phi (gm:d2r lat)
        dl  (gm:d2r (- lon cm))
        sp  (sin phi)
        q   (- (gm:atanh sp) (* gm:e (gm:atanh (* gm:e sp))))
        tt  (gm:sinh q)
        xi  (atan tt (cos dl))
        eta (gm:atanh (/ (sin dl) (sqrt (+ 1.0 (* tt tt)))))
        sx  xi
        sy  eta
        j   1)
  (foreach al gm:alpha
    (setq sx (+ sx (* al (sin (* 2 j xi)) (gm:cosh (* 2 j eta))))
          sy (+ sy (* al (cos (* 2 j xi)) (gm:sinh (* 2 j eta))))
          j  (1+ j)))
  (list (+ e0 (* k0 gm:aa sy)) (+ n0 (* k0 gm:aa sx))))

;;; (E N) -> (lat lon) do
(defun gm:tm-inv (e n cm k0 e0 n0 / xi eta xi1 eta1 chi phi lam j)
  (setq xi  (/ (- n n0) (* k0 gm:aa))
        eta (/ (- e e0) (* k0 gm:aa))
        xi1 xi
        eta1 eta
        j 1)
  (foreach b gm:beta
    (setq xi1  (- xi1  (* b (sin (* 2 j xi)) (gm:cosh (* 2 j eta))))
          eta1 (- eta1 (* b (cos (* 2 j xi)) (gm:sinh (* 2 j eta))))
          j    (1+ j)))
  (setq chi (gm:asin (/ (sin xi1) (gm:cosh eta1)))
        phi chi
        j 1)
  (foreach d gm:delta
    (setq phi (+ phi (* d (sin (* 2 j chi))))
          j   (1+ j)))
  (setq lam (atan (gm:sinh eta1) (cos xi1)))
  (list (gm:r2d phi) (+ cm (gm:r2d lam))))

;;; ---------------- Chuyen datum VN2000 <-> WGS84 -----------------------
(defun gm:geo->xyz (lat lon / phi lam sp nn)
  (setq phi (gm:d2r lat) lam (gm:d2r lon) sp (sin phi)
        nn (/ gm:a (sqrt (- 1.0 (* gm:e2 sp sp)))))
  (list (* nn (cos phi) (cos lam))
        (* nn (cos phi) (sin lam))
        (* nn (- 1.0 gm:e2) sp)))

(defun gm:xyz->geo (x y z / p phi i nn)
  (setq p (sqrt (+ (* x x) (* y y)))
        phi (atan z (* p (- 1.0 gm:e2)))
        i 0)
  (while (< i 6)
    (setq nn  (/ gm:a (sqrt (- 1.0 (* gm:e2 (sin phi) (sin phi)))))
          phi (atan (+ z (* gm:e2 nn (sin phi))) p)
          i   (1+ i)))
  (list (gm:r2d phi) (gm:r2d (atan y x))))

(defun gm:vn2wgs (lat lon / v x y z tx ty tz rx ry rz s)
  (setq v (gm:geo->xyz lat lon) x (car v) y (cadr v) z (caddr v)
        tx (nth 0 gm:h7) ty (nth 1 gm:h7) tz (nth 2 gm:h7)
        rx (nth 3 gm:h7) ry (nth 4 gm:h7) rz (nth 5 gm:h7) s (nth 6 gm:h7))
  (gm:xyz->geo
    (+ tx (* (+ 1.0 s) (+ x (- (* rz y)) (* ry z))))
    (+ ty (* (+ 1.0 s) (+ (* rz x) y (- (* rx z)))))
    (+ tz (* (+ 1.0 s) (+ (- (* ry x)) (* rx y) z)))))

(defun gm:wgs2vn (lat lon / v x y z tx ty tz rx ry rz s vx vy vz)
  (setq v (gm:geo->xyz lat lon) x (car v) y (cadr v) z (caddr v)
        tx (nth 0 gm:h7) ty (nth 1 gm:h7) tz (nth 2 gm:h7)
        rx (nth 3 gm:h7) ry (nth 4 gm:h7) rz (nth 5 gm:h7) s (nth 6 gm:h7)
        vx (/ (- x tx) (+ 1.0 s))
        vy (/ (- y ty) (+ 1.0 s))
        vz (/ (- z tz) (+ 1.0 s)))
  (gm:xyz->geo
    (+ vx (* rz vy) (- (* ry vz)))
    (+ (- (* rz vx)) vy (* rx vz))
    (+ (* ry vx) (- (* rx vy)) vz)))

;;; ---------------- Toa do ban ve <-> (lat lon) WGS84 -------------------
(defun gm:xy->ll (x y / ll)
  (if (= gm:cs 2)
    (list y x)
    (progn
      (setq ll (gm:tm-inv x y gm:cm (gm:k0) 500000.0 0.0))
      (if (and (= gm:cs 0) (= gm:datum 1))
        (gm:vn2wgs (car ll) (cadr ll))
        ll))))

(defun gm:ll->xy (lat lon / ll)
  (if (= gm:cs 2)
    (list lon lat)
    (progn
      (setq ll (if (and (= gm:cs 0) (= gm:datum 1))
                 (gm:wgs2vn lat lon)
                 (list lat lon)))
      (gm:tm-fwd (car ll) (cadr ll) gm:cm (gm:k0) 500000.0 0.0))))

;;; ---------------- Web Mercator / pixel --------------------------------
(defun gm:lonpx (lon z) (* (/ (+ lon 180.0) 360.0) 256.0 (expt 2.0 z)))
(defun gm:latpx (lat z / s)
  (setq s (sin (gm:d2r lat)))
  (* (- 0.5 (/ (log (/ (+ 1.0 s) (- 1.0 s))) (* 4.0 pi))) 256.0 (expt 2.0 z)))
(defun gm:pxlon (px z) (- (* (/ px (* 256.0 (expt 2.0 z))) 360.0) 180.0))
(defun gm:pxlat (py z / y)
  (setq y (* pi (- 1.0 (* 2.0 (/ py (* 256.0 (expt 2.0 z)))))))
  (gm:r2d (atan (gm:sinh y))))
(defun gm:px->xy (px py z) (gm:ll->xy (gm:pxlat py z) (gm:pxlon px z)))

;;; bbox lat/lon cua vung chon -> (latmin latmax lonmin lonmax) hoac nil
(defun gm:calc-bb (/ r)
  (setq r (vl-catch-all-apply
    '(lambda (/ pts lls lats lons)
       (setq pts (list (list (car gm:p1) (cadr gm:p1)) (list (car gm:p2) (cadr gm:p1))
                       (list (car gm:p2) (cadr gm:p2)) (list (car gm:p1) (cadr gm:p2))))
       (setq lls  (mapcar '(lambda (p) (gm:xy->ll (car p) (cadr p))) pts)
             lats (mapcar 'car lls)
             lons (mapcar 'cadr lls))
       (if (and (> (apply 'min lats) -84.0) (< (apply 'max lats) 84.0)
                (> (apply 'min lons) -179.0) (< (apply 'max lons) 179.0)
                (or (= gm:cs 2)
                    (and (< (abs (- (apply 'min lons) gm:cm)) 4.0)
                         (< (abs (- (apply 'max lons) gm:cm)) 4.0))))
         (list (apply 'min lats) (apply 'max lats) (apply 'min lons) (apply 'max lons))
         nil))
    nil))
  (if (vl-catch-all-error-p r) nil r))

;;; hinh hoc o muc zoom z:
;;; (px0 py0 px1 py1 w h tx0 ty0 tx1 ty1 so_tile)
(defun gm:geom (z / px0 py0 px1 py1 tx0 ty0 tx1 ty1)
  (setq px0 (fix (gm:lonpx (nth 2 gm:bb) z))
        px1 (gm:ceil (gm:lonpx (nth 3 gm:bb) z))
        py0 (fix (gm:latpx (nth 1 gm:bb) z))
        py1 (gm:ceil (gm:latpx (nth 0 gm:bb) z)))
  (if (<= px1 px0) (setq px1 (1+ px0)))
  (if (<= py1 py0) (setq py1 (1+ py0)))
  (setq tx0 (/ px0 256) ty0 (/ py0 256)
        tx1 (/ (1- px1) 256) ty1 (/ (1- py1) 256))
  (list px0 py0 px1 py1 (- px1 px0) (- py1 py0) tx0 ty0 tx1 ty1
        (* (float (1+ (- tx1 tx0))) (1+ (- ty1 ty0)))))

(defun gm:auto-zoom (/ z r g)
  (setq z 20 r nil)
  (while (and (>= z gm:zmin) (not r))
    (setq g (gm:geom z))
    (if (<= (max (nth 4 g) (nth 5 g)) 4096)
      (setq r z)
      (setq z (1- z))))
  (if r r gm:zmin))

(defun gm:zoom-line (z / g w h mpp kb sz latc)
  (setq gm:step "zoom-line")
  (setq g (gm:geom z) w (nth 4 g) h (nth 5 g)
        latc (/ (+ (nth 0 gm:bb) (nth 1 gm:bb)) 2.0)
        mpp (/ (* 156543.03392 (cos (gm:d2r latc))) (expt 2.0 z))
        kb  (/ (* (float w) h (if (= gm:fmt 1) 1.6 0.4)) 1024.0)
        sz  (if (> kb 1024.0)
              (strcat (rtos (/ kb 1024.0) 2 1) " MB")
              (strcat (rtos kb 2 0) " KB")))
  (strcat "Z" (itoa z) " | " (rtos mpp 2 2) " m/px | "
          (itoa w) "x" (itoa h) " px | "
          (rtos (nth 10 g) 2 0) " tile | ~" sz))

;;; ---------------- Hop thoai DCL ---------------------------------------
(defun gm:write-dcl (/ f p)
  (setq p (strcat (getvar "TEMPPREFIX") "gmap_dlg.dcl")
        f (open p "w"))
  (foreach l
    (list
      "gmap_dlg : dialog {"
      "  label = \"Chen anh Google Map vao ban ve\";"
      "  : boxed_column {"
      "    label = \"1. He toa do cua ban ve (X = Dong, Y = Bac)\";"
      "    : popup_list { key = \"cs\"; label = \"He toa do:\"; edit_width = 34; }"
      "    : edit_box { key = \"cm\"; label = \"Kinh tuyen truc (do):\"; edit_width = 12; }"
      "    : toggle { key = \"datum\"; label = \"Chuyen datum VN2000 sang WGS84 (7 tham so)\"; }"
      "    : row {"
      "      : button { key = \"chk\"; label = \"Xem vi tri tren Google Map\"; width = 26; fixed_width = true; }"
      "      : text { key = \"ctr\"; width = 34; }"
      "    }"
      "  }"
      "  : boxed_column {"
      "    label = \"2. Anh\";"
      "    : popup_list { key = \"mt\"; label = \"Nguon anh:\"; edit_width = 34; }"
      "    : popup_list { key = \"fmt\"; label = \"Dinh dang:\"; edit_width = 34; }"
      "    : toggle { key = \"backup\"; label = \"Tao thu muc backup anh (image_gmap canh file ban ve)\"; }"
      "    : text { label = \"    Bo tich = NHUNG anh vao ban ve (OLE), khong can copy kem file\"; }"
      "    : toggle { key = \"clip\"; label = \"Cat anh theo duong bao (IMAGECLIP) - chi khi co backup\"; }"
      "  }"
      "  : boxed_column {"
      "    label = \"3. Do net (zoom cang cao cang net nhung cang nang)\";"
      "    : list_box { key = \"zoom\"; width = 80; height = 12; fixed_width_font = true; }"
      "    : text { key = \"warn\"; width = 80; }"
      "  }"
      "  ok_cancel;"
      "}")
    (write-line l f))
  (close f)
  p)

(defun gm:read-tiles ()
  (setq gm:step "read-tiles")
  (setq gm:cs    (atoi (get_tile "cs"))
        gm:cm    (atof (get_tile "cm"))
        gm:datum (atoi (get_tile "datum"))
        gm:mt    (atoi (get_tile "mt"))
        gm:fmt   (atoi (get_tile "fmt"))
        gm:clip  (atoi (get_tile "clip"))
        gm:bk    (atoi (get_tile "backup"))
        gm:zoom  (+ gm:zmin (atoi (get_tile "zoom")))))

(defun gm:warn (/ g px mb)
  (if gm:bb
    (progn
      (setq g (gm:geom gm:zoom) px (* 1.0 (nth 4 g) (nth 5 g))
            mb (/ (* px 3.0) 1048576.0))
      (set_tile "warn"
        (cond
          ((or (> px 1.0e8) (> (nth 10 g) 2500.0))
           "QUA LON - hay giam muc zoom (toi da 100 trieu px / 2500 tile)")
          ((and (= gm:bk 0) (> px 8.0e6))
           (strcat "Nhung vao DWG: file DWG se tang ~" (rtos mb 2 0) " MB. Nen giam zoom."))
          ((> px 2.0e7)
           "Canh bao: anh lon, tai va mo se cham. Nen giam muc zoom.")
          ((= gm:bk 0)
           (strcat "Nhung vao DWG: file DWG se tang ~" (rtos mb 2 0) " MB."))
          (T ""))))))

(defun gm:refresh (/ z)
  (setq gm:step "refresh-mode")
  (mode_tile "cm" (if (= gm:cs 2) 1 0))
  (mode_tile "datum" (if (= gm:cs 0) 0 1))
  (mode_tile "clip" (if (= gm:bk 0) 1 0))
  (setq gm:step "refresh-bb")
  (setq gm:bb (gm:calc-bb))
  (setq gm:step "refresh-list")
  (start_list "zoom")
  (if gm:bb
    (progn
      (setq z gm:zmin)
      (while (<= z gm:zmax)
        (add_list (gm:zoom-line z))
        (setq z (1+ z)))))
  (end_list)
  (setq gm:step "refresh-settile")
  (if gm:bb
    (progn
      (set_tile "zoom" (itoa (- gm:zoom gm:zmin)))
      (set_tile "ctr" (strcat "Tam: "
                              (rtos (/ (+ (nth 0 gm:bb) (nth 1 gm:bb)) 2.0) 2 5) ", "
                              (rtos (/ (+ (nth 2 gm:bb) (nth 3 gm:bb)) 2.0) 2 5)))
      (gm:warn))
    (progn
      (set_tile "ctr" "Toa do khong hop le!")
      (set_tile "warn" "Kiem tra he toa do / kinh tuyen truc (ban ve phai X=Dong, Y=Bac)."))))

(defun gm:cb-geo ()
  (setq gm:step "cb-geo")
  (gm:read-tiles)
  (gm:refresh))

(defun gm:cb-check (/ sh url)
  (gm:cb-geo)
  (if gm:bb
    (progn
      (setq url (strcat "https://www.google.com/maps/@"
                        (rtos (/ (+ (nth 0 gm:bb) (nth 1 gm:bb)) 2.0) 2 6) ","
                        (rtos (/ (+ (nth 2 gm:bb) (nth 3 gm:bb)) 2.0) 2 6) ",17z"))
      (setq sh (vlax-create-object "WScript.Shell"))
      (if sh
        (progn (vlax-invoke-method sh 'Run url 1 :vlax-false)
               (vlax-release-object sh))))))

(defun gm:cb-ok (/ g)
  (setq gm:step "cb-ok")
  (gm:read-tiles)
  (setq gm:bb (gm:calc-bb))
  (if (not gm:bb)
    (alert "Toa do khong hop le. Kiem tra he toa do / kinh tuyen truc.")
    (progn
      (setq g (gm:geom gm:zoom))
      (if (or (> (* 1.0 (nth 4 g) (nth 5 g)) 1.0e8) (> (nth 10 g) 2500.0))
        (alert "Anh qua lon. Hay giam muc zoom.")
        (done_dialog 1)))))

(defun gm:dialog (/ dcl id r)
  (setq gm:step "dlg-ghi-dcl")
  (setq dcl (gm:write-dcl))
  (setq gm:step "dlg-load")
  (setq id (load_dialog dcl))
  (setq gm:step "dlg-new")
  (if (not (new_dialog "gmap_dlg" id))
    (progn (alert "Khong mo duoc hop thoai (DCL).") nil)
    (progn
      (setq gm:step "dlg-danh-sach")
      (start_list "cs")
      (add_list "VN2000 (mui 3 do, k=0.9999)")
      (add_list "UTM WGS84 (mui 6 do, k=0.9996)")
      (add_list "Kinh do / Vi do (X=Lon, Y=Lat)")
      (end_list)
      (start_list "mt")
      (add_list "Google - Ve tinh (Satellite)")
      (add_list "Google - Ve tinh + nhan (Hybrid)")
      (add_list "Google - Ban do duong (Roadmap)")
      (add_list "Esri - World Imagery (ve tinh)")
      (end_list)
      (start_list "fmt")
      (add_list "JPG (nhe, khuyen dung)")
      (add_list "PNG (nang hon)")
      (end_list)
      (setq gm:step "dlg-set-tile")
      (set_tile "cs" (itoa gm:cs))
      (set_tile "cm" (rtos gm:cm 2 4))
      (set_tile "datum" (itoa gm:datum))
      (set_tile "mt" (itoa gm:mt))
      (set_tile "fmt" (itoa gm:fmt))
      (set_tile "clip" (itoa gm:clip))
      (set_tile "backup" (itoa gm:bk))
      (setq gm:step "dlg-refresh")
      (gm:refresh)
      (setq gm:step "dlg-action")
      (action_tile "cs" "(gm:cb-geo)")
      (action_tile "cm" "(gm:cb-geo)")
      (action_tile "datum" "(gm:cb-geo)")
      (action_tile "fmt" "(gm:cb-geo)")
      (action_tile "backup" "(gm:cb-geo)")
      (action_tile "zoom" "(gm:read-tiles) (gm:warn)")
      (action_tile "chk" "(gm:cb-check)")
      (action_tile "accept" "(gm:cb-ok)")
      (setq gm:step "dlg-start")
      (setq r (start_dialog))
      (unload_dialog id)
      (= r 1))))

;;; ---------------- Tai + ghep tile bang PowerShell ---------------------
(defun gm:url ()
  (nth gm:mt
    '("https://mt1.google.com/vt/lyrs=s&hl=vi&gl=VN&x={x}&y={y}&z={z}"
      "https://mt1.google.com/vt/lyrs=s&hl=vi&gl=VN&x={x}&y={y}&z={z}"
      "https://mt1.google.com/vt/lyrs=m&hl=vi&gl=VN&x={x}&y={y}&z={z}"
      "https://services.arcgisonline.com/ArcGIS/rest/services/World_Imagery/MapServer/tile/{z}/{y}/{x}")))

;;; Lop phu (nhan: ten duong, dia danh, ranh gioi) chong len anh nen.
;;; Chi dung cho muc 1 (Ve tinh + nhan): lyrs=h la lop nhan trong suot.
(defun gm:url2 ()
  (if (= gm:mt 1)
    "https://mt1.google.com/vt/lyrs=h&hl=vi&gl=VN&x={x}&y={y}&z={z}"
    ""))

;;; Tra ve so tile loi (0 = tot) hoac nil neu that bai
(defun gm:download (g url out / ps res f sh h s s2)
  (setq ps  (strcat (getvar "TEMPPREFIX") "gmap_dl.ps1")
        res (strcat (getvar "TEMPPREFIX") "gmap_dl.res"))
  (if (findfile res) (vl-file-delete res))
  (if (findfile out) (vl-file-delete out))
  (setq f (open ps "w"))
  (foreach l
    (list
      "$ErrorActionPreference = 'Stop'"
      (strcat "$res = '" res "'")
      "try {"
      "[Net.ServicePointManager]::SecurityProtocol = [Net.SecurityProtocolType]::Tls12"
      "Add-Type -AssemblyName System.Drawing"
      "Add-Type -AssemblyName System.Net.Http"
      (strcat "$z = " (itoa gm:zoom) "; $px0 = " (itoa (nth 0 g)) "; $py0 = " (itoa (nth 1 g))
              "; $w = " (itoa (nth 4 g)) "; $h = " (itoa (nth 5 g)))
      (strcat "$tx0 = " (itoa (nth 6 g)) "; $ty0 = " (itoa (nth 7 g))
              "; $tx1 = " (itoa (nth 8 g)) "; $ty1 = " (itoa (nth 9 g)))
      (strcat "$tpl = '" url "'")
      (strcat "$tpl2 = '" (gm:url2) "'")
      (strcat "$out = '" out "'")
      "$cli = New-Object System.Net.Http.HttpClient"
      "$cli.Timeout = [TimeSpan]::FromSeconds(90)"
      "$cli.DefaultRequestHeaders.UserAgent.ParseAdd('Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/120.0 Safari/537.36')"
      "$bmp = New-Object System.Drawing.Bitmap($w, $h)"
      "$g = [System.Drawing.Graphics]::FromImage($bmp)"
      "$g.Clear([System.Drawing.Color]::Gray)"
      "$list = New-Object System.Collections.ArrayList"
      "for ($ty = $ty0; $ty -le $ty1; $ty++) { for ($tx = $tx0; $tx -le $tx1; $tx++) { [void]$list.Add(@($tx, $ty)) } }"
      "function Draw-Tiles($tp) {"
      "  $f = 0"
      "  for ($i = 0; $i -lt $list.Count; $i += 12) {"
      "    $m = [Math]::Min($i + 12, $list.Count)"
      "    $tasks = New-Object System.Collections.ArrayList"
      "    for ($j = $i; $j -lt $m; $j++) {"
      "      $t = $list[$j]"
      "      $u = $tp.Replace('{x}', [string]$t[0]).Replace('{y}', [string]$t[1]).Replace('{z}', [string]$z)"
      "      [void]$tasks.Add($cli.GetByteArrayAsync($u))"
      "    }"
      "    for ($j = $i; $j -lt $m; $j++) {"
      "      $t = $list[$j]"
      "      $bytes = $null"
      "      try { $bytes = $tasks[$j - $i].Result } catch {"
      "        try { $u = $tp.Replace('{x}', [string]$t[0]).Replace('{y}', [string]$t[1]).Replace('{z}', [string]$z); $bytes = $cli.GetByteArrayAsync($u).Result } catch { $bytes = $null }"
      "      }"
      "      if ($null -ne $bytes) {"
      "        $ms = New-Object System.IO.MemoryStream(,$bytes)"
      "        $img = [System.Drawing.Image]::FromStream($ms)"
      "        $g.DrawImage($img, [int]($t[0] * 256 - $px0), [int]($t[1] * 256 - $py0), 256, 256)"
      "        $img.Dispose(); $ms.Dispose()"
      "      } else { $f++ }"
      "    }"
      "  }"
      "  return $f"
      "}"
      "$fail = Draw-Tiles $tpl"
      "$ovfail = 0"
      "if ($tpl2 -ne '') { $ovfail = Draw-Tiles $tpl2 }"
      "$g.Dispose()"
      "if ($fail -gt ($list.Count / 2)) { throw 'Khong tai duoc tile (kiem tra Internet hoac bi chan)' }"
      (if (= gm:fmt 1)
        "$bmp.Save($out, [System.Drawing.Imaging.ImageFormat]::Png)"
        (strcat
          "$codec = [System.Drawing.Imaging.ImageCodecInfo]::GetImageEncoders() | Where-Object { $_.MimeType -eq 'image/jpeg' }; "
          "$ep = New-Object System.Drawing.Imaging.EncoderParameters(1); "
          "$ep.Param[0] = New-Object System.Drawing.Imaging.EncoderParameter([System.Drawing.Imaging.Encoder]::Quality, [long]"
          (itoa gm:jpgq) "); "
          "$bmp.Save($out, $codec, $ep)"))
      "$bmp.Dispose()"
      "@(('OK ' + $fail), ('OV ' + $ovfail)) | Set-Content -Path $res"
      "} catch { ('ERR ' + $_.Exception.Message) | Set-Content -Path $res }")
    (write-line l f))
  (close f)
  (setq sh (vlax-create-object "WScript.Shell"))
  (if (not sh)
    (progn (princ "\nKhong tao duoc WScript.Shell.") nil)
    (progn
      (vlax-invoke-method sh 'Run
        (strcat "powershell.exe -NoProfile -ExecutionPolicy Bypass -WindowStyle Hidden -File \"" ps "\"")
        0 :vlax-true)
      (vlax-release-object sh)
      (setq s nil)
      (if (findfile res)
        (progn (setq h (open res "r") s (read-line h) s2 (read-line h)) (close h)))
      (setq gm:ovfail 0)
      (if (and s2 (wcmatch s2 "OV *")) (setq gm:ovfail (atoi (substr s2 4))))
      (if (findfile ps) (vl-file-delete ps))
      (if (findfile res) (vl-file-delete res))
      (cond
        ((and s (wcmatch s "*OK*") (findfile out))
         (atoi (substr s (+ 1 (vl-string-search "OK" s) 2))))
        (T (princ (strcat "\nLoi tai anh: " (if s s "khong co phan hoi tu PowerShell"))) nil)))))

;;; ---------------- Chen anh vao ban ve ---------------------------------
(defun gm:ensure-layer (name)
  (if (not (tblsearch "LAYER" name))
    (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                   '(100 . "AcDbLayerTableRecord") (cons 2 name)
                   '(70 . 0) '(62 . 8) '(6 . "Continuous")))))

;;; Do rong THAT cua doi tuong (theo bounding box, khong tin thuoc tinh Width)
(defun gm:obj-width (obj / mn mx a b)
  (vla-getboundingbox obj 'mn 'mx)
  (setq a (vlax-safearray->list mn) b (vlax-safearray->list mx))
  (- (car b) (car a)))

;;; Chen anh, dat goc trai-duoi = ll, huong theo ll->lr, rong = |ll lr|
(defun gm:place (file ll lr / doc ms r en en0 w1 w2 p0 wd ang os fd)
  (setq doc (vla-get-activedocument (vlax-get-acad-object))
        ms  (vla-get-modelspace doc)
        wd  (distance ll lr)
        ang (angle ll lr)
        p0  (vlax-3d-point (list (car ll) (cadr ll) 0.0)))
  (setq r (vl-catch-all-apply 'vla-addraster (list ms file p0 1.0 0.0)))
  (if (vl-catch-all-error-p r)
    (progn ; du phong: lenh -IMAGE
      (setq os (getvar "OSMODE") fd (getvar "FILEDIA") en0 (entlast))
      (setvar "OSMODE" 0)
      (setvar "FILEDIA" 0)
      (vl-catch-all-apply
        '(lambda ()
           (command "_.-IMAGE" "_Attach" file (list (car ll) (cadr ll)) 1.0 0.0)
           (while (> (getvar "CMDACTIVE") 0) (command ""))))
      (setvar "FILEDIA" fd)
      (setvar "OSMODE" os)
      (setq en (entlast))
      (setq r (if (or (null en) (equal en en0)) nil (vlax-ename->vla-object en)))))
  (if r
    (progn
      (setq w1 (gm:obj-width r))
      (if (> w1 0.0) (vla-scaleentity r p0 (/ wd w1)))
      (setq w2 (gm:obj-width r))
      (if (and (> w2 0.0) (> (abs (- w2 wd)) (* 0.01 wd)))
        (vla-scaleentity r p0 (/ wd w2)))
      (princ (strcat "\nAnh sau khi scale: rong " (rtos (gm:obj-width r) 2 2)
                     " (can dat " (rtos wd 2 2) ")"))
      (if (> (abs ang) 1.0e-9) (vla-rotate r p0 ang))
      (vl-catch-all-apply 'vla-put-layer (list r "GGMAP_IMAGE"))
      r)
    nil))

(defun gm:do-clip (img-en bnd-en / r)
  (setq r (vl-catch-all-apply
    '(lambda ()
       (command "_.IMAGECLIP" img-en "_New" "_Select" bnd-en)
       (while (> (getvar "CMDACTIVE") 0) (command ""))
       T)))
  (not (vl-catch-all-error-p r)))

(defun gm:send-back (en)
  (vl-catch-all-apply
    '(lambda ()
       (command "_.DRAWORDER" en "" "_Back")
       (while (> (getvar "CMDACTIVE") 0) (command "")))))

;;; Thu muc backup anh: <thu muc DWG>\image_gmap\  -> tra ve duong dan file hoac nil
(defun gm:imgpath (base stamp ext / dir)
  (setq dir (strcat (getvar "DWGPREFIX") "image_gmap"))
  (if (not (vl-file-directory-p dir)) (vl-mkdir dir))
  (if (vl-file-directory-p dir)
    (strcat dir "\\" base "_ggmap_" stamp "." ext)
    nil))

;;; NHUNG anh vao DWG: dua anh vao clipboard (PowerShell) -> PASTECLIP (OLE nhung)
;;; Doi tuong OLE nam han trong DWG, van scale / xoay / di chuyen duoc.
(defun gm:place-ole (file ll lr / ps f sh wd ang p0 en0 en obj w1 mn mx a os oq)
  (setq gm:step "ole-clipboard")
  (setq ps (strcat (getvar "TEMPPREFIX") "gmap_clip.ps1")
        wd (distance ll lr)
        ang (angle ll lr)
        p0 (vlax-3d-point (list (car ll) (cadr ll) 0.0)))
  (setq f (open ps "w"))
  (foreach l
    (list
      "try {"
      "Add-Type -AssemblyName System.Windows.Forms"
      "Add-Type -AssemblyName System.Drawing"
      (strcat "$img = [System.Drawing.Image]::FromFile('" file "')")
      "$bmp = New-Object System.Drawing.Bitmap($img)"
      "$img.Dispose()"
      "$d = New-Object System.Windows.Forms.DataObject"
      "$d.SetImage($bmp)"
      "[System.Windows.Forms.Clipboard]::SetDataObject($d, $true)"
      "} catch { }")
    (write-line l f))
  (close f)
  (setq sh (vlax-create-object "WScript.Shell"))
  (if (not sh)
    nil
    (progn
      (vlax-invoke-method sh 'Run
        (strcat "powershell.exe -STA -NoProfile -ExecutionPolicy Bypass -WindowStyle Hidden -File \"" ps "\"")
        0 :vlax-true)
      (vlax-release-object sh)
      (if (findfile ps) (vl-file-delete ps))
      (setq gm:step "ole-paste")
      (setq en0 (entlast) os (getvar "OSMODE"))
      (setvar "OSMODE" 0)
      (setq oq (vl-catch-all-apply 'getvar (list "OLEQUALITY")))
      (vl-catch-all-apply 'setvar (list "OLEQUALITY" 3))
      (vl-catch-all-apply
        '(lambda ()
           (command "_.PASTECLIP" (list (car ll) (cadr ll)))
           (while (> (getvar "CMDACTIVE") 0) (command ""))))
      (if (not (vl-catch-all-error-p oq))
        (vl-catch-all-apply 'setvar (list "OLEQUALITY" oq)))
      (setvar "OSMODE" os)
      (setq en (entlast))
      (if (and en (not (equal en en0))
               (wcmatch (cdr (assoc 0 (entget en))) "OLE*"))
        (progn
          (setq obj (vlax-ename->vla-object en))
          (vl-catch-all-apply
            '(lambda ()
               ;; dua goc trai-duoi ve ll, scale cho dung rong, xoay theo huong ll->lr
               (vla-getboundingbox obj 'mn 'mx)
               (setq a (vlax-safearray->list mn))
               (vla-move obj (vlax-3d-point a) p0)
               (setq w1 (gm:obj-width obj))
               (if (> w1 0.0) (vla-scaleentity obj p0 (/ wd w1)))
               (if (> (abs ang) 1.0e-9) (vla-rotate obj p0 ang))
               (vla-put-layer obj "GGMAP_IMAGE")))
          obj)
        nil))))

;;; Ve hinh chu nhat 2 goc (thu lan luot: entmakex -> ActiveX -> lenh PLINE)
;;; Tra ve ename hoac nil
(defun gm:make-rect (x1 y1 x2 y2 / en r arr ms last0 os)
  (setq en nil)
  ;; cach 1: entmakex (khong phu thuoc entlast)
  (setq r (vl-catch-all-apply 'entmakex
            (list (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") '(100 . "AcDbPolyline")
                        '(90 . 4) '(70 . 1)
                        (cons 10 (list x1 y1)) (cons 10 (list x2 y1))
                        (cons 10 (list x2 y2)) (cons 10 (list x1 y2))))))
  (if (and r (not (vl-catch-all-error-p r)) (entget r)) (setq en r))
  ;; cach 2: ActiveX
  (if (not en)
    (progn
      (setq r (vl-catch-all-apply
        '(lambda ()
           (setq arr (vlax-make-safearray vlax-vbdouble '(0 . 7)))
           (vlax-safearray-fill arr (list x1 y1 x2 y1 x2 y2 x1 y2))
           (setq ms (vla-get-modelspace (vla-get-activedocument (vlax-get-acad-object))))
           (setq r (vla-addlightweightpolyline ms arr))
           (vla-put-closed r :vlax-true)
           (vlax-vla-object->ename r))))
      (if (and r (not (vl-catch-all-error-p r))) (setq en r))))
  ;; cach 3: lenh PLINE
  (if (not en)
    (progn
      (setq last0 (entlast) os (getvar "OSMODE"))
      (setvar "OSMODE" 0)
      (vl-catch-all-apply
        '(lambda ()
           (command "_.PLINE" (list x1 y1) (list x2 y1) (list x2 y2) (list x1 y2) "_C")
           (while (> (getvar "CMDACTIVE") 0) (command ""))))
      (setvar "OSMODE" os)
      (if (and (entlast) (not (equal (entlast) last0))) (setq en (entlast)))))
  en)

;;; ---------------- LENH CHINH ------------------------------------------
(defun c:chenanhgooglemap (/ *error* old-echo old-fd old-os opt sel lastent en obj mn mx
                             cx cy poly g dwgdir base stamp ext tmpimg final fails
                             ll lr ul img n w h mpp pa pb x1 y1 x2 y2 embedded)
  (vl-load-com)
  (setq old-echo (getvar "CMDECHO") old-fd (getvar "FILEDIA") old-os (getvar "OSMODE"))
  (defun *error* (m)
    (setvar "CMDECHO" old-echo)
    (setvar "FILEDIA" old-fd)
    (setvar "OSMODE" old-os)
    (if (and m (not (wcmatch (strcase m) "*CANCEL*,*QUIT*,*EXIT*")))
      (princ (strcat "\nLoi: " m " [buoc: " (if gm:step gm:step "?") "]")))
    (princ))
  (setq gm:step "bat-dau")
  (cond
    ((/= 1 (getvar "DWGTITLED"))
     (alert "Hay luu ban ve (QSAVE) truoc.\nAnh se duoc luu cung thu muc voi file DWG de chuyen sang may khac van thay anh."))
    ((/= 1 (getvar "WORLDUCS"))
     (alert "Hay dat UCS ve World (lenh UCS, chon W) roi chay lai lenh."))
    (T
     ;; ---- 1. Chon / ve duong bao ----
     (setq gm:step "hoi-lua-chon")
     (princ "\n(Hcn = ve hinh chu nhat bang 2 goc)")
     ;; Luu y: moi tu khoa phai co chu cai dau KHAC nhau (C / V / H),
     ;; neu khong "Chon" va "Chunhat" cung viet tat la "C" -> bi hieu thanh "Chon".
     (initget "Chon Ve Hcn")
     (setq opt (getkword "\nChon duong bao kin hoac [Chon/Ve/Hcn] <Ve>: "))
     (setq en nil)
     (cond
       ((and opt (wcmatch (strcase opt) "CHON*"))
        (setq gm:step "chon-doi-tuong")
        (setq sel (entsel "\nChon duong bao kin: "))
        (if (and sel (listp sel)) (setq en (car sel))))
       ((and opt (wcmatch (strcase opt) "HCN*"))
        (setq gm:step "ve-hcn")
        (setq pa (getpoint "\nChon goc thu nhat cua hinh chu nhat: "))
        (if pa (setq pb (getcorner pa "\nChon goc doi dien: ")))
        (if (and pa pb
                 (> (abs (- (car pa) (car pb))) 1.0e-9)
                 (> (abs (- (cadr pa) (cadr pb))) 1.0e-9))
          (progn
            (setq x1 (min (car pa) (car pb)) x2 (max (car pa) (car pb))
                  y1 (min (cadr pa) (cadr pb)) y2 (max (cadr pa) (cadr pb)))
            (setq en (gm:make-rect x1 y1 x2 y2)))))
       (T
        (setq gm:step "ve")
        (setq lastent (entlast))
        (princ "\nVe duong bao: chon cac diem, Enter de ket thuc (nhap C de khep kin):")
        (command "_.PLINE")
        (while (> (getvar "CMDACTIVE") 0) (command pause))
        (setq en (entlast))
        (if (or (null en) (equal en lastent)) (setq en nil))))
     (setq gm:step "bbox")
     (if (not en)
       (princ "\nKhong co duong bao. Da huy.")
       (progn
         (setq poly (member (cdr (assoc 0 (entget en))) '("LWPOLYLINE" "POLYLINE")))
         (setq obj (vlax-ename->vla-object en))
         (if poly
           (vl-catch-all-apply 'vla-put-closed (list obj :vlax-true)))
         (vla-getboundingbox obj 'mn 'mx)
         (setq gm:p1 (vlax-safearray->list mn)
               gm:p2 (vlax-safearray->list mx))
         (if (or (<= (- (car gm:p2) (car gm:p1)) 1.0e-9)
                 (<= (- (cadr gm:p2) (cadr gm:p1)) 1.0e-9))
           (alert "Duong bao co kich thuoc bang 0.")
           (progn
             (princ (strcat "\nVung chon: X " (rtos (car gm:p1) 2 2) " -> " (rtos (car gm:p2) 2 2)
                            " ; Y " (rtos (cadr gm:p1) 2 2) " -> " (rtos (cadr gm:p2) 2 2)
                            "  (rong " (rtos (- (car gm:p2) (car gm:p1)) 2 2)
                            " x cao " (rtos (- (cadr gm:p2) (cadr gm:p1)) 2 2) ")"))
             (setq gm:step "nhan-dang-he-toa-do")
             (setq cx (/ (+ (car gm:p1) (car gm:p2)) 2.0)
                   cy (/ (+ (cadr gm:p1) (cadr gm:p2)) 2.0))
             (cond
               ((and (< (abs cx) 180.0) (< (abs cy) 90.0)) (setq gm:cs 2))
               ((= gm:cs 2) (setq gm:cs 0)))
             (setq gm:bb (gm:calc-bb))
             (setq gm:zoom (if gm:bb (gm:auto-zoom) 18))
             (setq gm:step "hop-thoai")
             (if (not (gm:dialog))
               (princ "\nDa huy.")
               (progn
                 (setvar "CMDECHO" 0)
                 (setvar "OSMODE" 0)
                 (setq g (gm:geom gm:zoom)
                       dwgdir (getvar "DWGPREFIX")
                       base (vl-filename-base (getvar "DWGNAME"))
                       stamp (vl-string-subst "" "." (rtos (getvar "CDATE") 2 6))
                       ext (if (= gm:fmt 1) "png" "jpg")
                       tmpimg (strcat (getvar "TEMPPREFIX") "gmap_tmp_" stamp "." ext)
                       final nil)
                 (princ (strcat "\nDang tai " (rtos (nth 10 g) 2 0) " tile (Z" (itoa gm:zoom)
                                ", " (itoa (nth 4 g)) " x " (itoa (nth 5 g))
                                " px). Vui long cho, CAD se tam dung phan hoi..."))
                 (setq gm:step "tai-anh")
                 (setq fails (gm:download g (gm:url) tmpimg))
                 (cond
                   ((not fails)
                    (alert "Khong tai duoc anh. Kiem tra Internet / PowerShell / firewall, hoac giam muc zoom."))
                   ((and (= gm:bk 1)
                         (not (and (setq final (gm:imgpath base stamp ext))
                                   (vl-file-copy tmpimg final))))
                    (alert (strcat "Khong ghi duoc anh vao thu muc backup image_gmap:\n"
                                   (if final final "(khong tao duoc thu muc)"))))
                   (T
                    (if (= gm:bk 1) (vl-file-delete tmpimg))
                    (if (> fails 0)
                      (princ (strcat "\nCanh bao: " (itoa fails) " tile khong tai duoc (hien mau xam).")))
                    (if (and (= gm:mt 1) (> gm:ovfail 0))
                      (princ (strcat "\nCanh bao: " (itoa gm:ovfail) " tile NHAN (ten duong...) khong tai duoc.")))
                    ;; ---- 4. Chen anh ----
                    (setq gm:step "chen-anh")
                    (gm:ensure-layer "GGMAP_IMAGE")
                    (setq ll (gm:px->xy (nth 0 g) (nth 3 g) gm:zoom)
                          lr (gm:px->xy (nth 2 g) (nth 3 g) gm:zoom)
                          ul (gm:px->xy (nth 0 g) (nth 1 g) gm:zoom))
                    (princ (strcat "\nGoc anh LL=(" (rtos (car ll) 2 2) "," (rtos (cadr ll) 2 2)
                                   ") LR=(" (rtos (car lr) 2 2) "," (rtos (cadr lr) 2 2)
                                   ") UL=(" (rtos (car ul) 2 2) "," (rtos (cadr ul) 2 2) ")"))
                    (setq embedded nil img nil)
                    (if (= gm:bk 0)
                      (progn
                        (setq img (gm:place-ole tmpimg ll lr))
                        (if img
                          (setq embedded T)
                          (progn
                            (princ "\nKhong nhung duoc anh (OLE) - chuyen sang luu file trong image_gmap.")
                            (setq final (gm:imgpath base stamp ext))
                            (if (not (and final (vl-file-copy tmpimg final)))
                              (setq final nil))))
                        (if (findfile tmpimg) (vl-file-delete tmpimg))))
                    (if (and (not embedded) final)
                      (setq img (gm:place final ll lr)))
                    (if (not img)
                      (alert (strcat "Khong chen duoc anh bang ActiveX / -IMAGE.\nAnh da luu tai:\n" (if final final "(khong co)")
                                     "\nHay dung lenh IMAGEATTACH de chen thu cong."))
                      (progn
                        (setq gm:step "cat-anh-sap-xep")
                        (setq n (vlax-vla-object->ename img))
                        (if (and (= gm:clip 1) (not embedded))
                          (if poly
                            (if (not (gm:do-clip n en))
                              (princ "\nKhong cat duoc anh theo duong bao (bo qua)."))
                            (princ "\nDuong bao khong phai polyline - bo qua buoc cat anh.")))
                        (gm:send-back n)
                        (command "_.ZOOM" "_W" (list (car gm:p1) (cadr gm:p1)) (list (car gm:p2) (cadr gm:p2)))
                        (setq w (nth 4 g) h (nth 5 g)
                              mpp (/ (* 156543.03392 (cos (gm:d2r (/ (+ (nth 0 gm:bb) (nth 1 gm:bb)) 2.0))))
                                     (expt 2.0 gm:zoom)))
                        (princ (strcat "\nDa chen anh: " (itoa w) " x " (itoa h) " px, ~"
                                       (rtos mpp 2 2) " m/px, layer GGMAP_IMAGE."
                                       (if embedded
                                         "\nAnh da NHUNG vao ban ve (OLE) - chuyen may khong can copy kem file. Co the scale/xoay/di chuyen."
                                         (strcat "\nFile anh: " final
                                                 "\nKhi chuyen DWG sang may khac, hay copy kem thu muc image_gmap (cung thu muc voi DWG) hoac dung ETRANSMIT.")))))))))))))))) 
  (setvar "CMDECHO" old-echo)
  (setvar "FILEDIA" old-fd)
  (setvar "OSMODE" old-os)
  (princ))

(defun c:cam () (c:chenanhgooglemap))

(princ "\nDa nap CHENANHGOOGLEMAP. Go CAM hoac CHENANHGOOGLEMAP de chay.")
(princ)
