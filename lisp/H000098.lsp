;;; ==========================================================================
;;; H000098.LSP - CHB : TU DONG CHEN HOP CHIA TAI CAC NUT CUA MANG ONG DIEN
;;; Ban toi uu: sweep-line + bounding box (tim giao diem), sap xep-gom nhom theo
;;; khoa toa do (tim nut), cache block, khoi phuc bien he thong khi loi/ESC.
;;; Sua: ong noi tiep CUNG PHUONG (cung size) duoc gop thanh 1 tuyen -> KHONG chen hop
;;;      tai cac nut noi; chi chen hop 2T giua tuyen khi TONG chieu dai tuyen >= 15 m.
;;; ==========================================================================
(vl-load-com)
(if (not *chb-dir*) (setq *chb-dir* (strcat e_env_var "ELECTRIC\\")))   ; thu muc chua E-HOPCHIA*.dwg
(if (not *chb-maxrun*) (setq *chb-maxrun* 15000.0))                ; do dai toi da 1 doan ong thang (mm) = 15 m

;;; ---------- tien ich ----------
(defun chb:rs (v) (rtos (if (< (abs v) 5e-4) 0.0 v) 2 3))
(defun chb:key (p) (strcat (chb:rs (car p)) "," (chb:rs (cadr p))))   ; khoa luoi 1e-3
(defun chb:space ()
  (if (and (/= (getvar "CTAB") "Model") (= (getvar "CVPORT") 1)) (getvar "CTAB") "Model"))
(defun chb:angeq (a b / d)
  (setq d (abs (- a b)))
  (if (> d pi) (setq d (abs (- d (* 2 pi)))))
  (< d 0.05))

;; LUU Y: vl-sort loai bo phan tu "bang nhau" (ca 2 chieu deu tra nil) nen moi ham so sanh
;; ben duoi deu co khoa phu de khong lam mat du lieu.
(defun chb:seg< (a b)
  (if (= (nth 3 a) (nth 3 b)) (< (nth 7 a) (nth 7 b)) (< (nth 3 a) (nth 3 b))))
(defun chb:hit< (a b)                         ; a = (idx x y z)
  (cond ((< (car a) (car b)) t) ((> (car a) (car b)) nil)
        ((< (cadr a) (cadr b)) t) ((> (cadr a) (cadr b)) nil)
        (t (< (caddr a) (caddr b)))))
(defun chb:end< (a b)                         ; a = (key ang scale pt arc)
  (cond ((< (car a) (car b)) t) ((> (car a) (car b)) nil)
        ((< (cadr a) (cadr b)) t) ((> (cadr a) (cadr b)) nil)
        ((< (caddr a) (caddr b)) t) ((> (caddr a) (caddr b)) nil)
        (t (< (if (nth 4 a) 1 0) (if (nth 4 b) 1 0)))))

;;; ---------- 1. Trich doan thang: (p1 p2 scale xmin xmax ymin ymax idx) ----------
(defun chb:mkseg (p1 p2 sc idx arc)           ; arc = T neu la doan cung (bo goc FMR)
  (list p1 p2 sc (min (car p1) (car p2)) (max (car p1) (car p2))
        (min (cadr p1) (cadr p2)) (max (cadr p1) (cadr p2)) idx arc))

(defun chb:segs (ss / i ed xd s sc pts bls out n it ty c r)
  (setq n 0)
  (repeat (setq i (sslength ss))
    (setq ed (entget (ssname ss (setq i (1- i))) '("BILL_CONDUIT"))
          ty (cdr (assoc 0 ed)))
    (cond
      ;; ARC roi (goc bo tu FILLET giua 2 LINE): coi nhu doan cung, size = 0 (khong tao hop rieng)
      ((= ty "ARC")
       (setq c (cdr (assoc 10 ed)) r (cdr (assoc 40 ed)))
       (setq out (cons (chb:mkseg (polar c (cdr (assoc 50 ed)) r) (polar c (cdr (assoc 51 ed)) r) 0 n t) out)
             n (1+ n)))
      ((and (setq xd (assoc -3 ed))
            (setq s (cdr (assoc 1000 (cdadr xd))))
            (> (setq sc (atoi s)) 0))
       (if (= ty "LINE")
         (setq out (cons (chb:mkseg (cdr (assoc 10 ed)) (cdr (assoc 11 ed)) sc n nil) out) n (1+ n))
         (progn
           (setq pts nil bls nil)
           (foreach it ed
             (cond
               ((= (car it) 10) (setq pts (cons (list (cadr it) (caddr it) 0.0) pts) bls (cons 0.0 bls)))
               ((= (car it) 42) (setq bls (cons (cdr it) (cdr bls))))))   ; bulge cua dinh vua doc
           (setq pts (reverse pts) bls (reverse bls))
           ;; Pline kin: them doan cuoi -> dau
           (if (and (> (length pts) 2) (= 1 (logand 1 (cdr (assoc 70 ed)))))
             (setq pts (append pts (list (car pts)))))
           (while (cdr pts)
             (setq out (cons (chb:mkseg (car pts) (cadr pts) sc n (> (abs (car bls)) 1e-9)) out)
                   n (1+ n) pts (cdr pts) bls (cdr bls))))))))
  (reverse out))                               ; idx tang dan

;;; ---------- 2. Giao diem: sweep theo xmin + loc bounding box ----------
;; tra ve danh sach (idx x y z): moi giao diem ghi cho CA HAI doan (tinh 1 lan, khong tinh 2 lan)
(defun chb:hits (segs / tail s cand c int hits)
  (setq tail (vl-sort segs 'chb:seg<))
  (while tail
    (setq s (car tail) cand (cdr tail))
    (while (and cand (<= (nth 3 (car cand)) (+ (nth 4 s) 1e-4)))
      (setq c (car cand))
      (if (and (not (nth 8 s)) (not (nth 8 c))      ; doan cung khong cat/khong bi cat
               (<= (nth 5 c) (+ (nth 6 s) 1e-4)) (>= (nth 6 c) (- (nth 5 s) 1e-4))
               (setq int (inters (car s) (cadr s) (car c) (cadr c) t)))
        (setq hits (cons (cons (nth 7 s) int) (cons (cons (nth 7 c) int) hits))))
      (setq cand (cdr cand)))
    (setq tail (cdr tail)))
  hits)

;; Cat moi doan tai cac giao diem noi (bo giao diem trung dau mut), tra ve (p1 p2 scale arc)
(defun chb:split (segs hits / out s idx p1 p2 sc pts pt cur)
  (setq hits (vl-sort hits 'chb:hit<))
  (foreach s segs
    (setq idx (nth 7 s) p1 (car s) p2 (cadr s) sc (caddr s) pts nil)
    (while (and hits (= (caar hits) idx))
      (setq pt (cdar hits) hits (cdr hits))
      (if (and (not (equal pt p1 1e-4)) (not (equal pt p2 1e-4))
               (not (vl-some '(lambda (q) (equal pt q 1e-4)) pts)))
        (setq pts (cons pt pts))))
    (if (cdr pts) (setq pts (vl-sort pts '(lambda (a b) (< (distance p1 a) (distance p1 b))))))
    (setq cur p1)
    (foreach q pts (setq out (cons (list cur q sc (nth 8 s)) out) cur q))
    (setq out (cons (list cur p2 sc (nth 8 s)) out)))
  out)

;;; ---------- 3. Gom nut: sap xep theo khoa roi gom nhom (O(N log N)) ----------
;; tra ve danh sach (key pt scale angs arc scale-min); scale = size lon nhat, scale-min = nho nhat tai nut,
;; arc = T neu co it nhat 1 doan cung (goc bo) cham vao nut
(defun chb:nodes (fsegs / ends p1 p2 out ck pt sc angs ar mn a s e)
  (foreach s fsegs
    (setq p1 (car s) p2 (cadr s))
    (if (> (distance p1 p2) 1e-4)
      (setq ends (cons (list (chb:key p1) (angle p1 p2) (caddr s) p1 (cadddr s))
                       (cons (list (chb:key p2) (angle p2 p1) (caddr s) p2 (cadddr s)) ends)))))
  (foreach e (vl-sort ends 'chb:end<)
    (setq a (cadr e))
    (if (equal (car e) ck)
      (progn
        (setq sc (max sc (caddr e)))
        (if (> (caddr e) 0) (setq mn (if mn (min mn (caddr e)) (caddr e))))   ; size nho nhat (bo qua cung size 0)
        (if (nth 4 e) (setq ar t))
        (if (not (vl-some '(lambda (x) (chb:angeq x a)) angs)) (setq angs (cons a angs))))
      (progn
        (if ck (setq out (cons (list ck pt sc angs ar mn) out)))
        (setq ck (car e) pt (cadddr e) sc (caddr e) angs (list a) ar (nth 4 e)
              mn (if (> (caddr e) 0) (caddr e))))))
  (if ck (setq out (cons (list ck pt sc angs ar mn) out)))
  out)

;;; ---------- 3b. Gop cac doan thang NOI TIEP CUNG PHUONG thanh 1 tuyen ----------
(defun chb:end2< (a b)                        ; a = (key idx ang scale arc)
  (cond ((< (car a) (car b)) t) ((> (car a) (car b)) nil)
        (t (< (cadr a) (cadr b)))))

;; Nut "di thang": dung 2 doan thang (khong cung), cung size > 0, 2 nga doi nhau (~180 do).
;; g = nhom dau mut cung 1 nut; tra ve (key idxA idxB) hoac nil
(defun chb:thru (g / a b)
  (if (and (= (length g) 2)
           (setq a (car g) b (cadr g))
           (/= (cadr a) (cadr b))
           (not (nth 4 a)) (not (nth 4 b))
           (> (nth 3 a) 0) (= (nth 3 a) (nth 3 b))
           (chb:angeq (nth 2 a) (+ (nth 2 b) pi)))
    (list (car a) (cadr a) (cadr b))))

;; Diem cach dau tuyen khoang d (doc theo tuyen) -> (pt goc)
(defun chb:along (pts d / sl a b)
  (while (and (cddr pts) (> d (setq sl (distance (car pts) (cadr pts)))))
    (setq d (- d sl) pts (cdr pts)))
  (setq a (car pts) b (cadr pts) sl (distance a b))
  (list (mapcar '(lambda (u v) (+ u (* (- v u) (/ d sl)))) a b) (angle a b)))

;; Tra ve (runs thru-keys): runs = danh sach (pts scale tong-dai), pts = cac dinh theo thu tu;
;; thru-keys = khoa cac nut noi tiep cung phuong (khong chen hop tai day)
(defun chb:runs (fsegs / n ends info grp ck th pass todo s e p p1 p2 k1 k2 sc pts cur prev nxt tot out)
  (setq n 0)
  (foreach s fsegs                              ; s = (p1 p2 scale arc)
    (setq p1 (car s) p2 (cadr s) sc (caddr s) k1 (chb:key p1) k2 (chb:key p2))
    (if (and (> (distance p1 p2) 1e-4) (/= k1 k2))
      (progn
        (setq ends (cons (list k1 n (angle p1 p2) sc (cadddr s))
                         (cons (list k2 n (angle p2 p1) sc (cadddr s)) ends)))
        (if (and (not (cadddr s)) (> sc 0))
          (setq info (cons (list n p1 p2 sc k1 k2) info)))   ; (idx p1 p2 scale key1 key2)
        (setq n (1+ n)))))
  ;; tim cac nut di thang
  (foreach e (vl-sort ends 'chb:end2<)
    (if (equal (car e) ck)
      (setq grp (cons e grp))
      (progn
        (if (setq th (chb:thru grp)) (setq pass (cons th pass)))
        (setq ck (car e) grp (list e)))))
  (if (setq th (chb:thru grp)) (setq pass (cons th pass)))
  ;; noi cac doan thanh tuyen
  (setq todo (reverse info))
  (while todo
    (setq s (car todo) todo (cdr todo)
          pts (list (cadr s) (caddr s)) sc (nth 3 s))
    ;; keo dai ve phia p2
    (setq cur (nth 5 s) prev (car s))
    (while (and (setq th (assoc cur pass))
                (setq nxt (if (= (cadr th) prev) (caddr th) (cadr th)))
                (setq e (assoc nxt todo)))
      (setq todo (vl-remove e todo))
      (if (= (nth 4 e) cur)
        (setq pts (append pts (list (caddr e))) cur (nth 5 e))
        (setq pts (append pts (list (cadr e))) cur (nth 4 e)))
      (setq prev nxt))
    ;; keo dai ve phia p1
    (setq cur (nth 4 s) prev (car s))
    (while (and (setq th (assoc cur pass))
                (setq nxt (if (= (cadr th) prev) (caddr th) (cadr th)))
                (setq e (assoc nxt todo)))
      (setq todo (vl-remove e todo))
      (if (= (nth 5 e) cur)
        (setq pts (cons (cadr e) pts) cur (nth 4 e))
        (setq pts (cons (caddr e) pts) cur (nth 5 e)))
      (setq prev nxt))
    (setq tot 0.0 p1 (car pts))
    (foreach p (cdr pts) (setq tot (+ tot (distance p1 p)) p1 p))
    (setq out (cons (list pts sc tot) out)))
  (list (reverse out) (mapcar 'car pass)))

;;; ---------- 4. Chon loai hop + goc quay (logic giu nguyen ban goc) ----------
(defun chb:pick (sc angs / n a1 a2 a3 diff rawd stem pfx)
  (setq n (length angs) pfx (strcat "E-HOPCHIA" (itoa sc)) angs (vl-sort angs '<))
  (cond
    ((= n 1) (list (strcat pfx "-1") (- (car angs) pi)))
    ((= n 2)
     (setq a1 (car angs) a2 (cadr angs) diff (abs (- a1 a2)))
     (if (> diff pi) (setq diff (abs (- diff (* 2 pi)))))
     (if (> (abs (- diff pi)) 0.1)
       (progn
         (setq rawd (- a2 a1))
         (list (strcat pfx "-2V") (if (and (> rawd 1.4) (< rawd 1.7)) (- a1 pi) (- a2 pi))))
       (list (strcat pfx "-2T") a1)))
    ((= n 3)
     (setq a1 (car angs) a2 (cadr angs) a3 (caddr angs) stem nil)
     (if (< (abs (- (abs (- a1 a2)) pi)) 0.1) (setq stem a3))
     (if (< (abs (- (abs (- a2 a3)) pi)) 0.1) (setq stem a1))
     (if (< (abs (- (abs (- a1 a3)) pi)) 0.1) (setq stem a2))
     (list (strcat pfx "-3") (+ (if stem stem a1) (/ pi 2.0))))
    ((= n 4) (list (strcat pfx "-4") (car angs)))
    (t nil)))

;;; ---------- 5. Nap block tu o cung (co cache, moi ten block chi xu ly 1 lan) ----------
(defun chb:load-block (bn / path pre)
  (cond
    ((tblsearch "BLOCK" bn) t)
    ((setq path (findfile (strcat *chb-dir* bn ".dwg")))
     (setq pre (entlast))
     (command "_.-INSERT" path "0,0,0" 1 1 0)
     ;; chi xoa neu that su co doi tuong moi (ban cu co the xoa nham entity cuoi cung)
     (if (and (entlast) (not (equal (entlast) pre))) (entdel (entlast)))
     (if (tblsearch "BLOCK" bn) t))
    (t (princ (strcat "\nLoi: khong tim thay [" bn "] tren ban ve va trong " *chb-dir*)) nil)))

(defun chb:block-ok (bn / c)
  (if (not (setq c (assoc bn *chb-cache*)))
    (setq *chb-cache* (cons (setq c (cons bn (chb:load-block bn))) *chb-cache*)))
  (cdr c))

;;; ---------- LENH CHINH ----------
(defun c:CHB ( / *error* sv ss segs nodes old exist i nd pk
                n-ins n-skip n-miss n-bad n-arc n-diff n-thru
                fsegs s len k j p1 p2 ang bn key pt n-mid maxl rr runs thru r q)
  (defun *error* (m)
    (if sv (mapcar 'setvar '("OSMODE" "ATTREQ" "CMDECHO") sv))
    (if (and m (not (wcmatch (strcase m) "*CANCEL*,*QUIT*")))
      (princ (strcat "\nLoi: " m)))
    (princ))

  (regapp "BILL_CONDUIT")
  (prompt "\nQuet chon cac duong ong dien (LINE/PLINE ve bang lenh EE): ")
  (cond
    ((not (setq ss (ssget '((-4 . "<OR")
                              (-4 . "<AND") (0 . "LINE,LWPOLYLINE") (-3 ("BILL_CONDUIT")) (-4 . "AND>")
                              (0 . "ARC")                       ; cung goc bo (ong gio khong con layer co dinh)
                            (-4 . "OR>")))))
     (princ "\nKhong co duong ong dien nao duoc chon!"))
    ((not (setq segs (chb:segs ss)))
     (princ "\nKhong doc duoc du lieu ong (chua ve bang lenh EE?)."))
    (t
     (setq fsegs (chb:split segs (chb:hits segs))
           nodes (chb:nodes fsegs)
           rr    (chb:runs fsegs)               ; gop ong noi tiep cung phuong
           runs  (car rr)
           thru  (cadr rr))

     ;; Cac hop da co san (tranh chen trung khi chay CHB nhieu lan)
     (if (setq old (ssget "_X" (list '(0 . "INSERT") '(2 . "E-HOPCHIA*") (cons 410 (chb:space)))))
       (repeat (setq i (sslength old))
         (setq exist (cons (chb:key (cdr (assoc 10 (entget (ssname old (setq i (1- i))))))) exist))))

     (setq sv (list (getvar "OSMODE") (getvar "ATTREQ") (getvar "CMDECHO"))
           *chb-cache* nil n-ins 0 n-skip 0 n-miss 0 n-bad 0 n-arc 0 n-diff 0 n-thru 0 n-mid 0 maxl 0.0)
     (setvar "OSMODE" 0) (setvar "ATTREQ" 0) (setvar "CMDECHO" 0)

     (foreach nd nodes                          ; nd = (key pt scale angs arc scale-min)
       (cond
         ((null (nth 5 nd)))                    ; nut chi co cung, khong co ong -> bo qua
         ;; ong noi tiep cung phuong (cung size): KHONG chen hop tai nut noi
         ((member (car nd) thru) (setq n-thru (1+ n-thru)))
         ((member (car nd) exist) (setq n-skip (1+ n-skip)))
         ;; goc bo tron (FMR): nut co doan cung ma chi co <= 2 nga -> KHONG chen hop
         ((and (nth 4 nd) (<= (length (cadddr nd)) 2)) (setq n-arc (1+ n-arc)))
         ;; cac ong gap nhau khac size -> bo qua, khong chen hop
         ((and (nth 5 nd) (/= (nth 5 nd) (caddr nd))) (setq n-diff (1+ n-diff)))
         ((not (setq pk (chb:pick (caddr nd) (cadddr nd)))) (setq n-bad (1+ n-bad)))
         ((not (chb:block-ok (car pk))) (setq n-miss (1+ n-miss)))
         ((entmake (list '(0 . "INSERT") '(100 . "AcDbEntity") '(100 . "AcDbBlockReference")
                         (cons 2 (car pk)) (cons 10 (cadr nd)) (cons 50 (cadr pk))))
          (setq n-ins (1+ n-ins)))))

     ;; TUYEN ong thang (cac doan noi tiep cung phuong da gop; 2 dau la nut giao / gap khuc / dau mut)
     ;; co TONG dai >= *chb-maxrun* (15 m) -> chen hop 2 nga thang (2T) doc tuyen.
     ;; Tuyen > 30 m thi chia deu de moi khuc <= 15 m.
     (foreach r runs                             ; r = (pts scale tong-dai)
       (setq len (caddr r) maxl (max maxl len))
       ;; >= 15 m (co dung sai 0.001) - tuyen dung 15.000 m cung duoc chen
       (if (>= len (- *chb-maxrun* 1e-3))
         (progn
           (setq k  (max 1 (1- (fix (+ (/ len *chb-maxrun*) 0.999999999))))   ; so hop = ceil(len/max) - 1, toi thieu 1
                 bn (strcat "E-HOPCHIA" (itoa (cadr r)) "-2T")
                 j 1)
           (while (<= j k)
             (setq q   (chb:along (car r) (* len (/ (float j) (1+ k))))
                   pt  (car q)
                   ang (cadr q)
                   ang (if (>= ang pi) (- ang pi) ang)                    ; cung quy uoc goc voi hop 2T o chb:pick
                   key (chb:key pt))
             (cond
               ((member key exist))
               ((not (chb:block-ok bn)) (setq n-miss (1+ n-miss)))
               ((entmake (list '(0 . "INSERT") '(100 . "AcDbEntity") '(100 . "AcDbBlockReference")
                               (cons 2 bn) (cons 10 pt) (cons 50 ang)))
                (setq n-mid (1+ n-mid) exist (cons key exist))))
             (setq j (1+ j))))))

     (mapcar 'setvar '("OSMODE" "ATTREQ" "CMDECHO") sv)
     (princ (strcat "\nHoan thanh: " (itoa (length nodes)) " nut | chen " (itoa n-ins)
                    " | da co " (itoa n-skip) " | goc bo tron " (itoa n-arc) " | khac size " (itoa n-diff) " | noi tiep cung phuong (khong chen) " (itoa n-thru) " | hop giua tuyen dai " (itoa n-mid) " (tuyen thang dai nhat " (rtos (/ maxl 1000.0) 2 3) " m)" " | thieu block " (itoa n-miss)
                    " | nut >4 nga/khong xac dinh " (itoa n-bad)))))
  (princ))
(princ "\nCHB - Chen hop chia tu dong da san sang.")
(princ)
