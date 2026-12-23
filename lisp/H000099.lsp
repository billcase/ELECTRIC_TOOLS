;;; ==========================================================================
;;; H000099.LSP - FM / FMR : NOI ONG (FILLET) ;  TKDIEN : THONG KE ONG & HOP CHIA
;;; Ban toi uu: khoi phuc bien he thong ca khi ESC, bo conversion VLA khong can,
;;; tinh dao ham 1 lan, tao bang voi RegenerateTableSuppressed + dinh dang theo loai hang.
;;; ==========================================================================
(vl-load-com)

;;; ---------- tien ich dung chung ----------
;; lst = ((ten . gia-tri) ...) : dat bien he thong, tra ve danh sach gia tri cu de restore
(defun hv:setvars (lst / old p)
  (foreach p lst
    (setq old (cons (cons (car p) (getvar (car p))) old))
    (setvar (car p) (cdr p)))
  old)
(defun hv:restore (old / p) (foreach p old (setvar (car p) (cdr p))))

;;; ==========================================================================
;;; FM : noi 2 ong (R=0), tu dong bac cau vuong goc neu 2 ong song song
;;; ==========================================================================
(defun fm:parallel-p (d1 d2 / l1 l2)           ; |sin(goc)| < 0.05 ~ song song hoac doi song song
  (setq l1 (distance '(0 0 0) d1) l2 (distance '(0 0 0) d2))
  (and (> l1 1e-9) (> l2 1e-9)
       (< (abs (- (* (car d1) (cadr d2)) (* (cadr d1) (car d2)))) (* 0.05 l1 l2))))

;; Chi tinh hinh hoc, KHONG tao doi tuong. Tra ve (ep proj) neu can bac cau, nil neu khong
(defun fm:plan (sel1 sel2 ed1 / e1 e2 etype pon par d1 d2 ps pe i ep prj)
  (setq e1 (car sel1) e2 (car sel2) etype (cdr (assoc 0 ed1)))
  (if (and (not (equal e1 e2)) (wcmatch etype "LINE,LWPOLYLINE"))
    (progn
      (setq pon (vlax-curve-getClosestPointTo e1 (cadr sel1))
            par (vlax-curve-getParamAtPoint e1 pon)
            d1  (vlax-curve-getFirstDeriv e1 par)
            d2  (vlax-curve-getFirstDeriv e2 (vlax-curve-getParamAtPoint e2 (vlax-curve-getClosestPointTo e2 (cadr sel2)))))
      (if (fm:parallel-p d1 d2)
        (progn
          (if (= etype "LINE")
            (setq ps (vlax-curve-getStartPoint e1) pe (vlax-curve-getEndPoint e1))
            ;; kep chi so doan de khong vuot qua dau cuoi (ban cu tra nil khi bam vao dinh cuoi)
            (setq i  (min (fix par) (max 0 (1- (fix (vlax-curve-getEndParam e1)))))
                  ps (vlax-curve-getPointAtParam e1 i)
                  pe (vlax-curve-getPointAtParam e1 (1+ i))))
          (setq ep  (if (< (distance pon ps) (distance pon pe)) ps pe)
                prj (vlax-curve-getClosestPointTo e2 ep T))
          (if (> (distance ep prj) 0.1) (list ep prj)))))))

;; Tao doan cau (ke thua layer + mau + XDATA ong 1) bang 1 lan entmake, tra ve ename
(defun fm:make-bridge (ed1 ep prj / xd)
  (setq xd (assoc -3 ed1))
  (entmake (append (list '(0 . "LINE") (cons 8 (cdr (assoc 8 ed1))))
                   (if (assoc 62 ed1) (list (assoc 62 ed1)))      ; ke thua mau theo size cua ong 1
                   (list (cons 10 ep) (cons 11 prj))
                   (if xd (list xd))))
  (entlast))

;; Anh chup trang thai de biet FILLET co thuc su thay doi gi khong
(defun fm:snap (ents / out)
  (foreach e ents (setq out (cons (vl-catch-all-apply 'entget (list e)) out)))
  (cons (entlast) out))

;; Chay FILLET bang DIEM chon (giong het thao tac click tay).
;; QUAN TRONG: diem tu entsel nam o he WCS, con (command) hieu diem theo UCS hien hanh,
;; nen phai (trans pt 0 1). Ban cu truyen thang -> khi UCS khac WCS 2 lan chon bi lech,
;; roi vao cung 1 doan => "Cannot fillet an entity with itself" hoac khong lam gi.
(defun fm:fillet (ents pa pb / before)
  (setq before (fm:snap ents))
  (command "_.FILLET" "_non" (trans pa 0 1) "_non" (trans pb 0 1))
  (while (> (getvar "CMDACTIVE") 0) (command))      ; huy neu FILLET con treo
  (if (equal before (fm:snap ents))
    (prompt "\nKhong thay doi gi: 2 ong da noi san, hoac 2 diem chon cung nam tren 1 doan / song song.")
    (prompt "\nDa noi ong.")))

;; Fillet 2 lua chon; chan truoc truong hop chon trung 1 LINE (khong phai Pline)
(defun fm:pair (sel1 sel2)
  (if (and (equal (car sel1) (car sel2))
           (/= (cdr (assoc 0 (entget (car sel1)))) "LWPOLYLINE"))
    (prompt "\nHai lan chon cung la 1 doi tuong (LINE/ARC) - khong the noi voi chinh no.")
    (fm:fillet (list (car sel1) (car sel2)) (cadr sel1) (cadr sel2))))

(defun c:FM ( / *error* sv sel1 sel2 ed1 plan br)
  (defun *error* (m) (if sv (hv:restore sv)) (princ))
  (setq sv (hv:setvars '(("CMDECHO" . 0) ("FILLETRAD" . 0.0) ("PEDITACCEPT" . 1) ("TRIMMODE" . 1))))
  (if (and (setq sel1 (entsel "\nChon duong ong thu nhat (Goc noi): "))
           (setq sel2 (entsel "\nChon duong ong thu hai: ")))
    (progn
      (setq ed1  (entget (car sel1) '("BILL_CONDUIT"))
            plan (vl-catch-all-apply 'fm:plan (list sel1 sel2 ed1)))
      (if (and plan (not (vl-catch-all-error-p plan)))
        (progn                                     ; 2 ong song song -> bac cau roi noi
          (setq br (fm:make-bridge ed1 (car plan) (cadr plan)))
          (fm:fillet (list (car sel2) br) (cadr sel2)
                     (mapcar '(lambda (a b) (/ (+ a b) 2.0)) (car plan) (cadr plan))))
        (fm:pair sel1 sel2))))                     ; cung ong / khong song song / dong phang
  (hv:restore sv)
  (princ))

;;; ==========================================================================
;;; FMR : noi 2 ong bo tron goc (nho ban kinh R)
;;; ==========================================================================
(defun c:FMR ( / *error* sv rad sel1 sel2)
  (defun *error* (m) (if sv (hv:restore sv)) (princ))
  (setq sv (hv:setvars '(("CMDECHO" . 0) ("PEDITACCEPT" . 1) ("TRIMMODE" . 1))))
  (initget 4)
  (setq rad (getdist (strcat "\nNhap ban kinh bo tron R <" (rtos (getvar "FILLETRAD") 2 2) ">: ")))
  (if rad (setvar "FILLETRAD" rad))            ; R duoc nho lai co chu y nen khong restore
  (if (and (setq sel1 (entsel (strcat "\nChon duong ong thu nhat (R = " (rtos (getvar "FILLETRAD") 2 2) "): ")))
           (setq sel2 (entsel "\nChon duong ong thu hai: ")))
    (fm:pair sel1 sel2))
  (hv:restore sv)
  (princ))

;;; ==========================================================================
;;; TKDIEN : Thong ke ong dien va hop chia ra AutoCAD Table
;;; ==========================================================================
;; Doc ten block E-HOPCHIA<size>-<loai> -> (ten-loai kich-thuoc)
(defun parse-ebox (bname / pos size typecode)
  (if (wcmatch (strcase bname) "E-HOPCHIA*-*")
    (if (setq pos (vl-string-search "-" bname 9))
      (progn
        (setq size (substr bname 10 (- pos 9))
              typecode (substr bname (+ pos 2)))
        (list
          (cond ((= typecode "1")  "Hop chia 1 nga")
                ((= typecode "2V") "Hop chia 2 nga goc vuong")
                ((= typecode "2T") "Hop chia 2 nga thang")
                ((= typecode "3")  "Hop chia 3 nga")
                ((= typecode "4")  "Hop chia 4 nga")
                (t "Hop chia dien"))
          (strcat "D" size)))
      (list "Hop chia nga" ""))
    (list "Phu kien dien" bname)))             ; ban cu in thanh "D<ten block>"

(defun tk:filter (/ cond-list)
  (setq cond-list
    (list '(-4 . "<OR")
            '(-4 . "<AND") '(0 . "LINE,LWPOLYLINE") '(-3 ("BILL_CONDUIT")) '(-4 . "AND>")
            '(-4 . "<AND") '(0 . "INSERT") '(2 . "E-HOPCHIA*") '(-4 . "AND>")
          '(-4 . "OR>")))
  cond-list)

;; Cong don vao danh sach ket hop (key . value)
(defun tk:add (key v lst / old)
  (if (setq old (assoc key lst))
    (subst (cons key (+ (cdr old) v)) old lst)
    (cons (cons key v) lst)))

;; Do du lieu vao bang (bang dang bi suppress regenerate)
(defun tk:fill (tbl lst-pipe lst-fit / row info p f)
  (vla-settext tbl 0 0 "BANG THONG KE ONG & HOP CHIA DIEN")
  (vla-settext tbl 1 0 "STT")
  (vla-settext tbl 1 1 "Ten vat tu")
  (vla-settext tbl 1 2 "Kich thuoc")
  (vla-settext tbl 1 3 "SL / C.Dai")
  (vla-settext tbl 1 4 "Don vi")
  (setq row 2)
  (foreach p lst-pipe
    (vla-settext tbl row 0 (itoa (1- row)))
    (vla-settext tbl row 1 "Ong dien luon day PVC")
    (vla-settext tbl row 2 (strcat "D" (car p)))
    (vla-settext tbl row 3 (rtos (/ (cdr p) 1000.0) 2 2))   ; mm -> m
    (vla-settext tbl row 4 "m")
    (setq row (1+ row)))
  (foreach f lst-fit
    (setq info (parse-ebox (car f)))
    (vla-settext tbl row 0 (itoa (1- row)))
    (vla-settext tbl row 1 (car info))
    (vla-settext tbl row 2 (cadr info))
    (vla-settext tbl row 3 (itoa (cdr f)))
    (vla-settext tbl row 4 "Cai")
    (setq row (1+ row))))

;; Dinh dang: 3 lenh theo LOAI HANG (data/title/header) thay cho 2 lenh x moi o
(defun tk:format (tbl rows txth / r c)
  (if (vl-catch-all-error-p
        (vl-catch-all-apply
          '(lambda ()
             (foreach rt '(1 2 4)                  ; acDataRow, acTitleRow, acHeaderRow
               (vla-setalignment tbl rt 5)         ; acMiddleCenter
               (vla-settextheight tbl rt txth)))
          nil))
    (progn                                          ; du phong: dinh dang tung o nhu ban cu
      (setq r 0)
      (while (< r rows)
        (setq c 0)
        (while (< c 5)
          (vl-catch-all-apply 'vla-setcellalignment (list tbl r c 5))
          (vl-catch-all-apply 'vla-setcelltextheight (list tbl r c txth))
          (setq c (1+ c)))
        (setq r (1+ r)))))
  (setq c 0)
  (foreach cw (list (* txth 4) (* txth 16) (* txth 10) (* txth 8) (* txth 6))
    (vl-catch-all-apply 'vla-setcolumnwidth (list tbl c cw))
    (setq c (1+ c))))

(defun c:TKDIEN ( / ss i en ed etype xd size len lst-pipe lst-fit pt doc space tbl txth res flt)
  (regapp "BILL_CONDUIT")
  (setq txth 100.0)                                 ; chieu cao text bang (co the sua)
  (setq flt (tk:filter))
  (prompt "\nQuet chon vung can thong ke (Enter de quet toan bo ban ve): ")
  (if (not (setq ss (ssget flt)))
    ;; _X chi lay doi tuong trong khong gian hien hanh (ban cu quet ca cac layout -> dem trung)
    (setq ss (ssget "_X" (cons (cons 410 (if (and (/= (getvar "CTAB") "Model") (= (getvar "CVPORT") 1))
                                           (getvar "CTAB") "Model"))
                               flt))))
  (if ss
    (repeat (setq i (sslength ss))
      (setq en (ssname ss (setq i (1- i)))
            ed (entget en '("BILL_CONDUIT"))
            etype (cdr (assoc 0 ed)))
      (if (= etype "INSERT")
        (setq lst-fit (tk:add (cdr (assoc 2 ed)) 1 lst-fit))
        (if (and (setq xd (assoc -3 ed))
                 (setq size (cdr (assoc 1000 (cdadr xd)))))   ; bo qua XDATA hong
          (setq len (if (= etype "LINE")
                      (distance (cdr (assoc 10 ed)) (cdr (assoc 11 ed)))
                      (vlax-curve-getDistAtParam en (vlax-curve-getEndParam en)))
                lst-pipe (tk:add size len lst-pipe))))))

  (if (and (null lst-pipe) (null lst-fit))
    (prompt "\nKhong tim thay Ong dien luon day hoac Hop chia de thong ke.")
    (if (setq pt (getpoint "\nChon diem dat bang thong ke: "))
      (progn
        ;; sap xep: khoa phu de vl-sort khong loai bo phan tu
        (setq lst-pipe (vl-sort lst-pipe '(lambda (a b)
                         (if (= (atoi (car a)) (atoi (car b))) (< (car a) (car b)) (< (atoi (car a)) (atoi (car b))))))
              lst-fit  (vl-sort lst-fit '(lambda (a b) (< (car a) (car b)))))
        (setq doc   (vla-get-activedocument (vlax-get-acad-object))
              space (if (= (getvar "CVPORT") 1) (vla-get-paperspace doc) (vla-get-modelspace doc))
              tbl   (vla-addtable space (vlax-3d-point pt) (+ 2 (length lst-pipe) (length lst-fit)) 5 (* txth 2.5) (* txth 10)))
        (vla-put-regeneratetablesuppressed tbl :vlax-true)     ; chi regen 1 lan o cuoi
        (tk:format tbl (+ 2 (length lst-pipe) (length lst-fit)) txth)
        (setq res (vl-catch-all-apply 'tk:fill (list tbl lst-pipe lst-fit)))
        (vla-put-regeneratetablesuppressed tbl :vlax-false)    ; luon bat lai, ke ca khi loi
        (if (vl-catch-all-error-p res)
          (prompt (strcat "\nLoi khi do du lieu: " (vl-catch-all-error-message res)))
          (prompt "\nHoan thanh bang thong ke!")))))
  (princ))
