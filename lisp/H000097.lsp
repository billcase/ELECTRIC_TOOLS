;;; ==========================================================================
;;; H000097.LSP - EE : GAN DU LIEU ONG DIEN (1 NET) CHO LINE / LWPOLYLINE
;;; Ban toi uu: sua truc tiep doi tuong (entmod) - khong ve lai, khong doi UCS,
;;; khong goi command; chon nhieu doi tuong 1 lan.
;;; ==========================================================================
(vl-load-com)

;; Mau doi tuong theo size ong: 16->2 (vang), 20->3 (xanh la), 25->4 (cyan), 32->5 (xanh duong),
;; 40->6 (magenta), cac size con lai -> 7 (trang/den)
(defun ee:color (size)
  (cond ((= size 16) 2) ((= size 20) 3) ((= size 25) 4) ((= size 32) 5) ((= size 40) 6) (t 7)))

;; Gan vao LAYER HIEN HANH + doi MAU DOI TUONG theo size (khong doi layer, khong tao layer moi)
;; va gan XDATA, trong 1 lan entmod duy nhat. Tra ve nil neu that bai (vd layer bi khoa)
(defun ee:tag (en lay col xd / ed out it)
  (if (setq ed (entget en))
    (progn
      (foreach it ed
        (cond ((= (car it) 62))                                  ; bo mau cu (neu co)
              ((= (car it) 8)                                    ; layer -> layer hien hanh, ngay sau do la mau
               (setq out (cons (cons 62 col) (cons (cons 8 lay) out))))
              (t (setq out (cons it out)))))
      (entmod (append (reverse out) (list xd))))))

(defun c:EE ( / sz ss i n lay col xd pre en)
  (regapp "BILL_CONDUIT")              ; phai goi trong moi ban ve, khong dat o muc ngoai cung
  (if (not ssize) (setq ssize 20))     ; nho size lan truoc (giu ten bien cu de tuong thich)
  (initget 6)                          ; khong cho 0 va so am
  (setq sz (getint (strcat "\nNhap duong kinh ong dien <" (itoa ssize) ">: ")))
  (if sz (setq ssize sz))
  (setq lay (getvar "CLAYER")                ; layer hien hanh cua CAD
        col (ee:color ssize)
        xd  (list -3 (list "BILL_CONDUIT" (cons 1000 (itoa ssize))))
        n   0)
  (prompt "\nChon LINE/PLINE de gan ong (Enter de tu ve Pline): ")
  (if (setq ss (ssget '((0 . "LINE,LWPOLYLINE"))))
    (repeat (setq i (sslength ss))
      (if (ee:tag (ssname ss (setq i (1- i))) lay col xd) (setq n (1+ n))))
    (progn
      (setq pre (entlast))
      (command "_.pline")
      (while (> (getvar "CMDACTIVE") 0) (command pause))
      (setq en (entlast))
      ;; chi gan khi thuc su co Pline moi (ban cu co the gan nham entlast cu neu huy lenh)
      (if (and en (not (equal en pre)) (ee:tag en lay col xd)) (setq n 1))))
  (princ (strcat "\nDa gan ong D" (itoa ssize) " (mau " (itoa col) ", layer " lay ") cho " (itoa n) " doi tuong."))
  (princ))

(defun conduitpipe () (c:EE))          ; giu ten ham cu de tuong thich
(princ "\nEE - Gan du lieu ong dien (1 net) da san sang.")
(princ)
