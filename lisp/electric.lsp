;============================================================================
; * INSERT BLOCK ELECTRIC - AUTOCAD & ZWCAD FULL COMPATIBLE
; Email: ngocbach@gmail.com
; Tel: 0985600078
;============================================================================

;; Đường dẫn chứa thư mục Block
(setq *ELEC-PATH* (strcat e_env_var "ELECTRIC\\"))

;; Hàm chèn Block hỗ trợ chọn điểm đặt và tự động đặt góc xoay = 0
(defun INS-BLK (blkName scale / fullPath)
  (if (not (tblsearch "block" blkName))
    (progn
      (setq fullPath (strcat *ELEC-PATH* blkName ".dwg"))
      (if (findfile fullPath)
        (command "_.-INSERT" fullPath "_S" scale pause)
        (princ (strcat "\n[Error] DWG file not found: " fullPath))
      )
    )
    (command "_.-INSERT" blkName "_S" scale pause)
  )
)

;; ============================================================================
;; LỆNH T1
;; ============================================================================
(defun t1 (/ nf1 nef2 st101 scale)
  (initget "1 2 3 4 5 6 7 1-Box20 2-Box25 3-HopChia 4-DeAm 5-DeAmTuong 6-KhopRen 7-MatCat B20 B25 HC DA DAT KNR MC BOX-CHIA20 BOX-CHIA25 HOP-CHIA DE-AM DE-AM-TUONG KHOP-NOI-REN MAT-CAT")
  (setq nf1 (getkword "\nSelect type [1-Box20 / 2-Box25 / 3-HopChia / 4-DeAm / 5-DeAmTuong / 6-KhopRen / 7-MatCat] <1>: "))
  (if (or (null nf1) (= nf1 "")) (setq nf1 "1"))

  (cond
    ;; --- Nhóm BOX-CHIA 20 ---
    ((member (strcase nf1) '("1" "1-BOX20" "B20" "BOX-CHIA20" "BOX20"))
     (initget "1 2 3 4 5 1-1Duong 2-2Thang 3-2Vuong 4-3Duong 5-4Duong 1D 2T 2V 3D 4D HOP-CHIA20-1-DUONG HOP-CHIA20-2-DUONG-THANG HOP-CHIA20-2-DUONG-VUONG HOP-CHIA20-3-DUONG HOP-CHIA20-4-DUONG")
     (setq nef2 (getkword "\nSelect Type [1-1Duong / 2-2Thang / 3-2Vuong / 4-3Duong / 5-4Duong] <3>: "))
     (if (or (null nef2) (= nef2 "")) (setq nef2 "3"))
     (cond
       ((member (strcase nef2) '("1" "1-1DUONG" "1D" "HOP-CHIA20-1-DUONG")) (setq st101 "E-HOPCHIA20-1"))
       ((member (strcase nef2) '("2" "2-2THANG" "2T" "HOP-CHIA20-2-DUONG-THANG")) (setq st101 "E-HOPCHIA20-2T"))
       ((member (strcase nef2) '("3" "3-2VUONG" "2V" "HOP-CHIA20-2-DUONG-VUONG")) (setq st101 "E-HOPCHIA20-2V"))
       ((member (strcase nef2) '("4" "4-3DUONG" "3D" "HOP-CHIA20-3-DUONG")) (setq st101 "E-HOPCHIA20-3"))
       ((member (strcase nef2) '("5" "5-4DUONG" "4D" "HOP-CHIA20-4-DUONG")) (setq st101 "E-HOPCHIA20-4"))
     )
    )

    ;; --- Nhóm BOX-CHIA 25 ---
    ((member (strcase nf1) '("2" "2-BOX25" "B25" "BOX-CHIA25" "BOX25"))
     (initget "1 2 3 4 5 1-1Duong 2-2Thang 3-2Vuong 4-3Duong 5-4Duong 1D 2T 2V 3D 4D HOP-CHIA25-1-DUONG HOP-CHIA25-2-DUONG-THANG HOP-CHIA25-2-DUONG-VUONG HOP-CHIA25-3-DUONG HOP-CHIA25-4-DUONG")
     (setq nef2 (getkword "\nSelect Type [1-1Duong / 2-2Thang / 3-2Vuong / 4-3Duong / 5-4Duong] <3>: "))
     (if (or (null nef2) (= nef2 "")) (setq nef2 "3"))
     (cond
       ((member (strcase nef2) '("1" "1-1DUONG" "1D" "HOP-CHIA25-1-DUONG")) (setq st101 "E-HOPCHIA25-1"))
       ((member (strcase nef2) '("2" "2-2THANG" "2T" "HOP-CHIA25-2-DUONG-THANG")) (setq st101 "E-HOPCHIA25-2T"))
       ((member (strcase nef2) '("3" "3-2VUONG" "2V" "HOP-CHIA25-2-DUONG-VUONG")) (setq st101 "E-HOPCHIA25-2V"))
       ((member (strcase nef2) '("4" "4-3DUONG" "3D" "HOP-CHIA25-3-DUONG")) (setq st101 "E-HOPCHIA25-3"))
       ((member (strcase nef2) '("5" "5-4DUONG" "4D" "HOP-CHIA25-4-DUONG")) (setq st101 "E-HOPCHIA25-4"))
     )
    )

    ;; --- Nhóm HỘP CHIA LỚN ---
    ((member (strcase nf1) '("3" "3-HOPCHIA" "HC" "HOP-CHIA" "HOPCHIA"))
     (initget "1 2 3 4 5 1-HopChia80 2-HopChia110 3-HopChia160 4-HopChia185 5-HopChia235 80 110 160 185 235 HOP-CHIA-80 HOP-CHIA-110 HOP-CHIA-160 HOP-CHIA-185 HOP-CHIA-235")
     (setq nef2 (getkword "\nSelect Type [1-HopChia80 / 2-HopChia110 / 3-HopChia160 / 4-HopChia185 / 5-HopChia235] <1>: "))
     (if (or (null nef2) (= nef2 "")) (setq nef2 "1"))
     (cond
       ((member (strcase nef2) '("1" "1-HOPCHIA80" "80" "HOP-CHIA-80")) (setq st101 "E-HOPCHIA80x80"))
       ((member (strcase nef2) '("2" "2-HOPCHIA110" "110" "HOP-CHIA-110")) (setq st101 "E-HOPCHIA110x110"))
       ((member (strcase nef2) '("3" "3-HOPCHIA160" "160" "HOP-CHIA-160")) (setq st101 "E-HOPCHIA160x160"))
       ((member (strcase nef2) '("4" "4-HOPCHIA185" "185" "HOP-CHIA-185")) (setq st101 "E-HOPCHIA185x185"))
       ((member (strcase nef2) '("5" "5-HOPCHIA235" "235" "HOP-CHIA-235")) (setq st101 "E-HOPCHIA235x235"))	   
     )
    )

    ;; --- Các loại đơn ---
    ((member (strcase nf1) '("4" "4-DEAM" "DA" "DE-AM" "DEAM")) (setq st101 "E-DEAM"))
    ((member (strcase nf1) '("5" "5-DEAMTUONG" "DAT" "DE-AM-TUONG" "DEAMTUONG")) (setq st101 "E-DEAMTUONG"))
    ((member (strcase nf1) '("6" "6-KHOPREN" "KNR" "KHOP-NOI-REN" "KHOPREN")) (setq st101 "E-KHOPNOIREN"))
    ((member (strcase nf1) '("7" "7-MATCAT" "MC" "MAT-CAT" "MATCAT")) (setq st101 "E-MATCAT"))
  )

  (if st101
    (progn
      (setq scale (getreal "\nEnter scale for block <1>: "))
      (if (null scale) (setq scale 1.0))
      (INS-BLK st101 scale)
      (princ (strcat "\nDynamic block inserted: " st101))
    )
  )
  (princ)
)

;; ============================================================================
;; LỆNH T2
;; ============================================================================
(defun t2 (/ nf2 nef3 st102)
  (initget "TRUNKING LADDER CABLE-TRAY")
  (setq nf2 (getkword "\nSelect fitting type [Trunking /Ladder /Cable-tray] <Trunking>: "))
  (if (or (null nf2) (= nf2 "")) (setq nf2 "Trunking"))

  (cond
    ;; --- Nhóm Trunking ---
    ((member (strcase nf2) '("TRUNKING"))
     (initget "1 2 3 4 5 6 7 1-Cross 2-Elbow90 3-Elbow45 4-Elbowdown 5-Elbowup 6-Tee 7-Reducer 1C 2E 3E 4D 5U 6T 7R CROSS ELBOW-45 ELBOW-90 ELBOW-DOWN ELBOW-UP TEE REDUCER")
     (setq nef3 (getkword "\nSelect Type [1-Cross /2-Elbow90 /3-Elbow45 /4-Elbowdown /5-Elbowup /6-Tee /7-Reducer] <2>: "))
     (if (or (null nef3) (= nef3 "")) (setq nef3 "2"))
     (cond
       ((member (strcase nef3) '("1" "1-Cross" "1C" "CROSS")) (setq st102 "trunk_cross"))
       ((member (strcase nef3) '("2" "2-Elbow90" "2E" "ELBOW-90")) (setq st102 "trunk_elbow90"))
       ((member (strcase nef3) '("3" "3-Elbow45" "3E" "ELBOW-45")) (setq st102 "trunk_elbow45"))
       ((member (strcase nef3) '("4" "4-Elbowdown" "4D" "ELBOW-DOWN")) (setq st102 "trunk_elbowdown"))
       ((member (strcase nef3) '("5" "5-Elbowup" "5U" "ELBOW-UP")) (setq st102 "trunk_elbowup"))
       ((member (strcase nef3) '("6" "6-Tee" "6T" "TEE")) (setq st102 "trunk_tee"))	   
       ((member (strcase nef3) '("7" "7-Reducer" "7R" "REDUCER")) (setq st102 "trunk_reducer"))	   
     )
    )

    ;; --- Nhóm Ladder ---
    ((member (strcase nf2) '("LADDER"))
     (initget "1 2 3 4 5 6 7 1-Cross 2-Elbow90 3-Elbow45 4-Elbowdown 5-Elbowup 6-Tee 7-Reducer 1C 2E 3E 4D 5U 6T 7R CROSS ELBOW-45 ELBOW-90 ELBOW-DOWN ELBOW-UP TEE REDUCER")
     (setq nef3 (getkword "\nSelect Type [1-Cross /2-Elbow90 /3-Elbow45 /4-Elbowdown /5-Elbowup /6-Tee /7-Reducer] <2>: "))
     (if (or (null nef3) (= nef3 "")) (setq nef3 "2"))
     (cond
       ((member (strcase nef3) '("1" "1-Cross" "1C" "CROSS")) (setq st102 "Ladder_cross"))
       ((member (strcase nef3) '("2" "2-Elbow90" "2E" "ELBOW-90")) (setq st102 "Ladder_elbow90"))
       ((member (strcase nef3) '("3" "3-Elbow45" "3E" "ELBOW-45")) (setq st102 "Ladder_elbow45"))
       ((member (strcase nef3) '("4" "4-Elbowdown" "4D" "ELBOW-DOWN")) (setq st102 "Ladder_elbowdown"))
       ((member (strcase nef3) '("5" "5-Elbowup" "5U" "ELBOW-UP")) (setq st102 "Ladder_elbowup"))
       ((member (strcase nef3) '("6" "6-Tee" "6T" "TEE")) (setq st102 "Ladder_tee"))	   
       ((member (strcase nef3) '("7" "7-Reducer" "7R" "REDUCER")) (setq st102 "Ladder_reducer"))	   
     )
    )

    ;; --- Nhóm tray ---
    ((member (strcase nf2) '("CABLE-TRAY"))
     (initget "1 2 3 4 5 6 7 1-Cross 2-Elbow90 3-Elbow45 4-Elbowdown 5-Elbowup 6-Tee 7-Reducer 1C 2E 3E 4D 5U 6T 7R CROSS ELBOW-45 ELBOW-90 ELBOW-DOWN ELBOW-UP TEE REDUCER")
     (setq nef3 (getkword "\nSelect Type [1-Cross /2-Elbow90 /3-Elbow45 /4-Elbowdown /5-Elbowup /6-Tee /7-Reducer] <2>: "))
     (if (or (null nef3) (= nef3 "")) (setq nef3 "2"))
     (cond
       ((member (strcase nef3) '("1" "1-Cross" "1C" "CROSS")) (setq st102 "Cabletray_cross"))
       ((member (strcase nef3) '("2" "2-Elbow90" "2E" "ELBOW-90")) (setq st102 "Cabletray_elbow90"))
       ((member (strcase nef3) '("3" "3-Elbow45" "3E" "ELBOW-45")) (setq st102 "Cabletray_elbow45"))
       ((member (strcase nef3) '("4" "4-Elbowdown" "4D" "ELBOW-DOWN")) (setq st102 "Cabletray_elbowdown"))
       ((member (strcase nef3) '("5" "5-Elbowup" "5U" "ELBOW-UP")) (setq st102 "Cabletray_elbowup"))
       ((member (strcase nef3) '("6" "6-Tee" "6T" "TEE")) (setq st102 "Cabletray_tee"))	   
       ((member (strcase nef3) '("7" "7-Reducer" "7R" "REDUCER")) (setq st102 "Cabletray_reducer"))	   
     )
    )
  ) ;; <-- FIX 1: ĐÃ THÊM DẤU ĐÓNG NGOẶC CHO HÀM (cond ...) TỔNG Ở ĐÂY

  (if st102
    (progn
      (INS-BLK st102 1.0) ;; <-- FIX 2: BỎ CHỮ 'pause' DO HÀM INS-BLK CHỈ NHẬN 2 ĐỐI SỐ
      (princ (strcat "\nDynamic block inserted: " st102))
    )
  )
  (princ)
)

;; ============================================================================
;; LỆNH T3
;; ============================================================================
(defun t3 (/ nf3 st103)
  (initget "1 2 3 4 5 6 7 8 9 10 1-DeAmDoi 2-Data 3-Tel 4-TVData 5-TelDataTV 6-DienDoi 7-DienDon 8-TV 9-CongTacDon 10-CongTacDoi DAD DATA TEL TVD TTD DD DN TV CTD CT2 DE-AM-DOI O-CAM-DATA O-CAM-TEL O-CAM-TV-DATA O-CAM-TEL-DATA-TV O-CAM-DIEN-DOI O-CAM-DIEN-DON O-CAM-TV 0-CAM-TV CONG-TAC-DON CONG-TAC-DOI")
  (setq nf3 (getkword "\nSelect type [1-DeAmDoi / 2-Data / 3-Tel / 4-TVData / 5-TelDataTV / 6-DienDoi / 7-DienDon / 8-TV / 9-CongTacDon / 10-CongTacDoi] <10>: "))
  (if (or (null nf3) (= nf3 "")) (setq nf3 "10"))

  (cond
    ((member (strcase nf3) '("1" "1-DEAMDOI" "DAD" "DE-AM-DOI")) (setq st103 "E-DEAMDOI"))
    ((member (strcase nf3) '("2" "2-DATA" "DATA" "O-CAM-DATA")) (setq st103 "E-OCAMDATA"))
    ((member (strcase nf3) '("3" "3-TEL" "TEL" "O-CAM-TEL")) (setq st103 "E-OCAMTEL"))
    ((member (strcase nf3) '("4" "4-TVDATA" "TVD" "O-CAM-TV-DATA")) (setq st103 "E-OCAMTVDATA"))
    ((member (strcase nf3) '("5" "5-TELDATATV" "TTD" "O-CAM-TEL-DATA-TV")) (setq st103 "E-OCAMTELDATATV"))
    ((member (strcase nf3) '("6" "6-DIENDOI" "DD" "O-CAM-DIEN-DOI")) (setq st103 "E-OCAMDIENDOI"))
    ((member (strcase nf3) '("7" "7-DIENDON" "DN" "O-CAM-DIEN-DON")) (setq st103 "E-OCAMDIENDON"))
    ((member (strcase nf3) '("8" "8-TV" "TV" "O-CAM-TV" "O-CAM-TV")) (setq st103 "E-OCAMTV"))
    ((member (strcase nf3) '("9" "9-CONGTACDON" "CTD" "CONG-TAC-DON")) (setq st103 "E-CONGTACDON"))
    ((member (strcase nf3) '("10" "10-CONGTACDOI" "CT2" "CONG-TAC-DOI")) (setq st103 "E-CONGTACDOI"))
  )

  (if st103
    (progn
      (INS-BLK st103 1.0)
      (princ (strcat "\nDynamic block inserted: " st103))
    )
  )
  (princ)
)

;; ============================================================================
;; HÀM ĐIỀU KHIỂN CHÍNH VÀ BẪY LỖI
;; ============================================================================
(defun ELEC_2DFITT (NUT / *error* oldCmd oldBlip oldOsm oldDzin oldPlw oldErr)
  (setq oldCmd  (getvar "CMDECHO")
        oldBlip (getvar "BLIPMODE")
        oldOsm  (getvar "OSMODE")
        oldDzin (getvar "DIMZIN")
        oldPlw  (getvar "PLINEWID")
        oldErr  *error*
  )

  (defun *error* (msg)
    (setvar "CMDECHO" oldCmd)
    (setvar "BLIPMODE" oldBlip)
    (setvar "OSMODE" oldOsm)
    (setvar "DIMZIN" oldDzin)
    (setvar "PLINEWID" oldPlw)
    (setq *error* oldErr)
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*")))
      (princ (strcat "\nError: " msg))
    )
    (princ)
  )

  (setvar "CMDECHO" 0)
  (setvar "BLIPMODE" 0)
  (setvar "DIMZIN" 0)
  (setvar "PLINEWID" 0)

  (cond
    ((= NUT "T1") (t1))
    ((= NUT "T2") (t2))
    ((= NUT "T3") (t3))
  )

  (*error* nil)
  (princ)
)

(defun C:T1 () (ELEC_2DFITT "T1"))
(defun C:T2 () (ELEC_2DFITT "T2"))
(defun C:T3 () (ELEC_2DFITT "T3"))
