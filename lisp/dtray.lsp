(vl-load-com)

;; =========================================================================
;; T4 PRO - ZWCAD/AUTOCAD CABLE TRAY ROUTING
;; Email: ngocbach@gmail.com
;; Tel: 0985600078
;; =========================================================================

;; --- 1. BIẾN TOÀN CỤC ---
(if (not *syst_name*) (setq *syst_name* "LADDER"))
(if (not *wt_val*)    (setq *wt_val* "500"))
(if (not *stdt_len*)  (setq *stdt_len* "300000"))
(if (not *tray_type*) (setq *tray_type* "ladder"))
(if (not *elev_val*)  (setq *elev_val* "3000"))
(if (not *t4_cur_elev*) (setq *t4_cur_elev* 3000.0))
(setq *t4_filter_elev* nil)
;; [FIX 1] e_env_var chua duoc dinh nghia trong file -> strcat nil gay loi ngay khi load.
;; Uu tien e_env_var (neu da co o noi khac), neu khong thi dung thu muc chua dtray.lsp.
;; [FIX 1] e_env_var chua duoc dinh nghia trong file -> strcat nil gay loi ngay khi load.
;; Uu tien e_env_var (neu da co o noi khac), neu khong thi dung thu muc chua dtray.lsp.
(setq *tray_folder*
  (strcat
    (cond
      ((and (boundp 'e_env_var) (= (type e_env_var) 'STR) (/= e_env_var ""))
       (if (member (substr e_env_var (strlen e_env_var)) '("\\" "/")) e_env_var (strcat e_env_var "\\")))
      ((findfile "ELECTRIC_TOOLS.lsp")
       (strcat (vl-filename-directory (findfile "ELECTRIC_TOOLS.lsp")) "\\"))
      ((findfile "startup_electric_autocad.lsp")
       (strcat (vl-filename-directory (findfile "startup_electric_autocad.lsp")) "\\"))
      (t ""))
    "electric\\"))
;; Chiều dài cút côn thu (reducer) - chỉnh theo block thật của bạn
(if (not *reducer_len*) (setq *reducer_len* 300.0))
;; Chiều dài khoảng lùi mỗi bên cho cụm cút lên/xuống (Up+Down = 250 + 250 = 500mm)
(if (not *ud_len*) (setq *ud_len* 250.0))
;; Dịch điểm chèn cụm cút Up/Down để 2 đầu X chồng khít tại tâm (cút 1 tiến 50, cút 2 lùi 50)
(if (not *ud_shift*) (setq *ud_shift* 50.0))
;; Bật/tắt Auto Snap góc 45/90 theo ống trước
(if (not *auto_snap_init*) (setq *auto_snap* T *auto_snap_init* T))

;; --- 2. HÀM TOÁN HỌC & TỌA ĐỘ ---
(defun dtr (a) (* pi (/ a 180.0)))
(defun rtd (a) (* 180.0 (/ a pi)))
(defun _norm_ang (a) (while (> a pi) (setq a (- a (* 2.0 pi)))) (while (<= a (- pi)) (setq a (+ a (* 2.0 pi)))) a)

(defun _deg_360 (rad / d)
  (setq d (rtd rad))
  (while (< d 0.0) (setq d (+ d 360.0)))
  (while (>= d 360.0) (setq d (- d 360.0)))
  d
)

;; BẢO VỆ TỌA ĐỘ NGHIÊM NGẶT NHẤT: Trả về nil nếu có bất kỳ thành phần nào không phải số
(defun _pt_z (pt z_val)
  (if (and pt (vl-consp pt) (>= (length pt) 2) (numberp (car pt)) (numberp (cadr pt)))
    (list (float (car pt)) (float (cadr pt)) (if (numberp z_val) (float z_val) 0.0))
    nil
  )
)

(defun _valid_pt (pt)
  (and pt (vl-consp pt) (>= (length pt) 2) (numberp (car pt)) (numberp (cadr pt)))
)

;; Entity còn sống? (entget vẫn trả dữ liệu cho entity đã xoá nên không dùng được)
(defun _ent_alive (e / o)
  (and e (= (type e) 'ENAME)
       (setq o (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
       (not (vl-catch-all-error-p o))
       (not (vlax-erased-p o)))
)

;; Góc quay INSERT: nhóm 50 vắng mặt khi góc = 0
(defun _ent_ang (ed / a) (if (setq a (assoc 50 ed)) (cdr a) 0.0))
(defun _xy (p) (list (car p) (cadr p)))

(defun _is_ignored (e ign)
  (cond
    ((null ign) nil)
    ((= (type ign) 'ENAME) (equal e ign))
    ((vl-consp ign) (if (member e ign) T nil))
    (t nil)
  )
)

;; --- 2B. HÀM TÍNH CÚT 45/90 & AUTO SNAP GÓC 45/90 ---
;; Block gốc ở góc 0°:
;;   - elbow90: 2 miệng mở hướng 0° và 90°
;;   - elbow45: 2 miệng mở hướng 0° và 135°
;; => Rẽ trái (diff > 0): elbow90 = ang_in + 90°, elbow45 = ang_in + 45°
;; => Rẽ phải (diff < 0): cả elbow90 và elbow45 đều = ang_in + 180°
(defun _calc_elbow_info (ang_in ang_out wtr / diff d_deg)
  (if (and (numberp ang_in) (numberp ang_out) (numberp wtr))
    (progn
      (setq diff (_norm_ang (- ang_out ang_in))
            d_deg (abs (rtd diff)))
      (cond
        ((and (>= d_deg 80.0) (<= d_deg 100.0))
         (list "elbow90"
               (+ (/ wtr 2.0) 150.0)
               (_norm_ang (if (> diff 0.0) (+ ang_in (/ pi 2.0)) (+ ang_in pi))))
        )
        ((and (>= d_deg 38.0) (<= d_deg 52.0))
         (list "elbow45"
               (+ (/ wtr 2.0) 100.0)
               (_norm_ang (if (> diff 0.0) (+ ang_in (/ pi 4.0)) (+ ang_in pi))))
        )
        (t nil)
      )
    )
    nil
  )
)

;; Auto Snap: ep huong ve boi so 45 do.
;; limit_90 = T (khi co prev_ang): khoa toi da +-90 do, tranh quay nguoc de len ong cu.
;; limit_90 = nil (doan dau tien): cho phep du 8 huong (0, +-45, +-90, +-135, 180).
(defun _snap_pt_to_angles (p1 p2 ref_ang limit_90 / dist rel_deg k max_k)
  (if (and (_valid_pt p1) (_valid_pt p2) (numberp ref_ang) (> (setq dist (distance p1 p2)) 1.0))
    (progn
      (setq rel_deg (rtd (_norm_ang (- (angle p1 p2) ref_ang)))
            k       (fix (+ 0.5 (abs (/ rel_deg 45.0))))
            max_k   (if limit_90 2 4))
      (if (> k max_k) (setq k max_k))
      (if (< rel_deg 0.0) (setq k (- k)))
      (_pt_z (polar p1 (_norm_ang (+ ref_ang (dtr (* k 45.0)))) dist)
             (if (>= (length p1) 3) (caddr p1) 0.0))
    )
    p2
  )
)

;; Bật/cập nhật tia Polar Tracking trực quan trên AutoCAD/ZWCAD theo ref_ang
;; old_polar = (list old_as old_pang old_pmode old_padd old_ortho)
(defun _apply_polar_snap (ref_ang enable old_polar / a_deg r_mod is_orth add_str off cur_as cur_pm)
  (if enable
    (progn
      (vl-catch-all-apply 'setvar (list "ORTHOMODE" 0))
      (setq cur_as (getvar "AUTOSNAP"))
      (if (numberp cur_as) (vl-catch-all-apply 'setvar (list "AUTOSNAP" (logior cur_as 8))))
      (setq cur_pm (getvar "POLARMODE"))
      (if (numberp cur_pm) (vl-catch-all-apply 'setvar (list "POLARMODE" (logior cur_pm 4))))
      (if (not (numberp ref_ang)) (setq ref_ang 0.0))
      (setq a_deg (_deg_360 ref_ang)
            r_mod (rem a_deg 90.0)
            is_orth (< (min r_mod (- 90.0 r_mod)) 0.2))
      (if is_orth
        (progn
          (vl-catch-all-apply 'setvar (list "POLARANG" (dtr 45.0)))
          (vl-catch-all-apply 'setvar (list "POLARADDANG" "45;135;225;315"))
        )
        (progn
          (vl-catch-all-apply 'setvar (list "POLARANG" (dtr 90.0)))
          (setq add_str "")
          (foreach off '(0.0 45.0 -45.0 90.0 -90.0 135.0 -135.0 180.0)
            (setq add_str (strcat add_str (if (= add_str "") "" ";") (rtos (_deg_360 (+ ref_ang (dtr off))) 2 2)))
          )
          (vl-catch-all-apply 'setvar (list "POLARADDANG" add_str))
        )
      )
    )
    (if (and old_polar (vl-consp old_polar))
      (progn
        (if (numberp (nth 0 old_polar)) (vl-catch-all-apply 'setvar (list "AUTOSNAP" (nth 0 old_polar))))
        (if (numberp (nth 1 old_polar)) (vl-catch-all-apply 'setvar (list "POLARANG" (nth 1 old_polar))))
        (if (numberp (nth 2 old_polar)) (vl-catch-all-apply 'setvar (list "POLARMODE" (nth 2 old_polar))))
        (if (= (type (nth 3 old_polar)) 'STR) (vl-catch-all-apply 'setvar (list "POLARADDANG" (nth 3 old_polar))))
        (if (numberp (nth 4 old_polar)) (vl-catch-all-apply 'setvar (list "ORTHOMODE" (nth 4 old_polar))))
      )
    )
  )
)

;; --- 3. HÀM TIỆN ÍCH LAYER, COM & NHẬN DIỆN BLOCK ---
;; Kiểm tra & bỏ đóng băng / mở khóa / bật hiển thị 1 layer
;; Trả về T nếu có bỏ đóng băng (để regen khung nhìn)
(defun _ensure_layer_ready (lay_name / acdoc layers lay_obj did_thaw did_unlock did_on msg_act)
  (if (and lay_name (= (type lay_name) 'STR) (/= lay_name ""))
    (progn
      (setq acdoc  (vla-get-ActiveDocument (vlax-get-acad-object))
            layers (vl-catch-all-apply 'vla-get-Layers (list acdoc)))
      (if (not (vl-catch-all-error-p layers))
        (progn
          (setq lay_obj (vl-catch-all-apply 'vla-Item (list layers lay_name)))
          (if (not (vl-catch-all-error-p lay_obj))
            (progn
              ;; Bỏ đóng băng nếu đang đóng băng (Freeze)
              (if (= (vl-catch-all-apply 'vla-get-Freeze (list lay_obj)) :vlax-true)
                (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-Freeze (list lay_obj :vlax-false))))
                  (setq did_thaw T)
                )
              )
              ;; Mở khóa nếu đang khóa (Lock)
              (if (= (vl-catch-all-apply 'vla-get-Lock (list lay_obj)) :vlax-true)
                (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-Lock (list lay_obj :vlax-false))))
                  (setq did_unlock T)
                )
              )
              ;; Bật hiển thị nếu đang tắt (Off)
              (if (= (vl-catch-all-apply 'vla-get-LayerOn (list lay_obj)) :vlax-false)
                (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-LayerOn (list lay_obj :vlax-true))))
                  (setq did_on T)
                )
              )
              (setq msg_act "")
              (if did_thaw   (setq msg_act (strcat msg_act (if (/= msg_act "") ", " "") "bo dong bang")))
              (if did_unlock (setq msg_act (strcat msg_act (if (/= msg_act "") ", " "") "mo khoa")))
              (if did_on     (setq msg_act (strcat msg_act (if (/= msg_act "") ", " "") "bat hien thi")))
              (if (/= msg_act "")
                (princ (strcat "\n[Layer " lay_name "] Da tu dong: " msg_act "."))
              )
            )
          )
        )
      )
    )
  )
  did_thaw
)

;; Kiểm tra & chuẩn bị Layer 0 + Layer hiện hành trước khi vẽ / chỉnh sửa
(defun _prepare_layers ( / cur_lay need_regen acdoc)
  (setq *stage* "_prepare_layers"
        need_regen (_ensure_layer_ready "0")
        cur_lay    (getvar "CLAYER"))
  (if (and cur_lay (= (type cur_lay) 'STR) (/= (strcase cur_lay) "0"))
    (if (_ensure_layer_ready cur_lay)
      (setq need_regen T)
    )
  )
  (if need_regen
    (progn
      (setq acdoc (vla-get-ActiveDocument (vlax-get-acad-object)))
      (vl-catch-all-apply 'vla-Regen (list acdoc 0))
    )
  )
)

(defun _get_eff_name (ent / obj bname)
  (if (and ent (= (type ent) 'ENAME) (entget ent))
    (progn
      (setq *stage* "eff_name:assoc2")
      (setq bname (cdr (assoc 2 (entget ent))))
      (setq *stage* (strcat "eff_name:wcmatch bname=" (vl-princ-to-string bname)))
      (if (wcmatch (strcase bname) "`*U*")
        (progn
          (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
          (if (not (vl-catch-all-error-p obj))
            (if (vlax-property-available-p obj 'EffectiveName) (setq bname (vla-get-EffectiveName obj)))
          )
        )
      )
      bname
    )
    ""
  )
)

(defun _load_block_silent (blkname filepath / doc ms pt obj res)
  (if (tblsearch "BLOCK" blkname) (setq res T)
    (progn
      (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
            ms (vla-get-ModelSpace doc)
            pt (vlax-3d-point '(0.0 0.0 0.0)))
      (if (findfile filepath)
        (progn
          (setq obj (vl-catch-all-apply 'vla-InsertBlock (list ms pt filepath 1.0 1.0 1.0 0.0)))
          (if (not (vl-catch-all-error-p obj)) (progn (vla-Delete obj) (setq res T)))
        )
      )
    )
  )
  res
)

;; QUÉT TÊN BLOCK CHUẨN ĐỊNH DẠNG: LADDER_W500L3000
(defun _parse_tray_full_info (bname / up pos_w pos_l typ w_val l_val src_blk t_pref temp_str)
  (setq *stage* (strcat "parse:strcase bname=" (vl-princ-to-string bname)))
  (setq up (strcase bname))
  (cond
    ((wcmatch up "LADDER_W#*L#*") (setq typ "LADDER" t_pref "LAD" src_blk "laddertemp"))
    ((wcmatch up "TRAY_W#*L#*")   (setq typ "TRAY"   t_pref "TRY" src_blk "traytemp"))
    ((wcmatch up "TRUNK_W#*L#*")  (setq typ "TRUNK"  t_pref "TRK" src_blk "trunkingtemp"))
  )
  (if (and typ
           (setq pos_w (vl-string-search "_W" up))
           (setq pos_l (vl-string-search "L" up pos_w)))
    (progn
      (setq temp_str (substr up (+ pos_w 3) (- pos_l (+ pos_w 2))))
      (setq w_val (atof temp_str))
      (setq temp_str (substr up (+ pos_l 2)))
      (setq l_val (atof temp_str))
      (if (and (numberp w_val) (> w_val 0.0) (numberp l_val) (> l_val 0.0))
        (list w_val l_val typ t_pref src_blk)
        nil
      )
    )
  )
)


;; --- 3B. QUẢN LÝ XDATA CAO ĐỘ (APPID: T4_TRAY) ---
;; Cấu trúc XDATA gắn lên mỗi block INSERT:
;;   (1040 . elev)   - Cao độ hiện tại (mm)
;;   (1040 . elev2)  - Cao độ đích (mm, khác elev ở block elbowup/elbowdown)
;;   (1000 . syst)   - Loại máng: LADDER / TRAY / TRUNK
;;   (1000 . kind)   - Hạng mục: STRAIGHT / ELBOW90 / ELBOW45 / TEE / CROSS / REDUCER / ELBOWUP / ELBOWDOWN
;;   (1040 . w1)     - Bề rộng chính W1 (mm)
;;   (1040 . val2)   - Chiều dài L (máng thẳng) hoặc bề rộng nhánh W2 (phụ kiện)

(defun _t4_regapp ()
  (if (not (tblsearch "APPID" "T4_TRAY"))
    (regapp "T4_TRAY")
  )
)

(defun _same_elev (e1 e2)
  (and (numberp e1) (numberp e2) (< (abs (- (float e1) (float e2))) 5.0))
)

(defun _set_tray_xdata (ent elev elev2 syst kind w1 val2 / ed xd)
  (if (and ent (_ent_alive ent) (numberp elev))
    (progn
      (_t4_regapp)
      (if (not (numberp elev2)) (setq elev2 elev))
      (if (not (= (type syst) 'STR)) (setq syst "LADDER"))
      (if (not (= (type kind) 'STR)) (setq kind "STRAIGHT"))
      (if (not (numberp w1)) (setq w1 0.0))
      (if (not (numberp val2)) (setq val2 0.0))
      (setq ed (entget ent '("T4_TRAY"))
            xd (list -3
                 (list "T4_TRAY"
                   (cons 1040 (float elev))
                   (cons 1040 (float elev2))
                   (cons 1000 (strcase syst))
                   (cons 1000 (strcase kind))
                   (cons 1040 (float w1))
                   (cons 1040 (float val2))
                 )
               ))
      (if (assoc -3 ed)
        (entmod (subst xd (assoc -3 ed) ed))
        (entmod (append ed (list xd)))
      )
    )
  )
)

;; Đọc đầy đủ XDATA -> (list elev elev2 syst kind w1 val2) hoặc nil
(defun _get_tray_xdata (ent / ed xd app_data lst e1)
  (if (and ent (_ent_alive ent))
    (progn
      (setq ed (entget ent '("T4_TRAY"))
            xd (assoc -3 ed))
      (if (and xd (setq app_data (assoc "T4_TRAY" (cdr xd))))
        (progn
          (setq lst (cdr app_data))
          (if (>= (length lst) 6)
            (list (cdr (nth 0 lst)) (cdr (nth 1 lst))
                  (cdr (nth 2 lst)) (cdr (nth 3 lst))
                  (cdr (nth 4 lst)) (cdr (nth 5 lst)))
            (if (setq e1 (assoc 1040 lst))
              (list (cdr e1) (cdr e1) "" "" 0.0 0.0)
              nil
            )
          )
        )
        nil
      )
    )
    nil
  )
)

;; Lấy cao độ (mm) từ XDATA; nếu block cũ chưa có XDATA thì lấy tọa độ Z điểm chèn
(defun _get_tray_elev (ent / xd ed p10)
  (if (and ent (_ent_alive ent))
    (if (setq xd (_get_tray_xdata ent))
      (float (nth 0 xd))
      (if (and (setq ed (entget ent)) (setq p10 (cdr (assoc 10 ed))) (>= (length p10) 3))
        (float (caddr p10))
        0.0
      )
    )
    0.0
  )
)

;; Lấy cao độ đích (mm) của block (chỉ khác cao độ gốc ở elbowup/elbowdown)
(defun _get_tray_elev2 (ent / xd)
  (if (setq xd (_get_tray_xdata ent))
    (float (nth 1 xd))
    (_get_tray_elev ent)
  )
)

;; Cập nhật cao độ XDATA (tự suy luận lại thông tin từ tên block nếu block chưa có XDATA)
(defun _set_tray_elev (ent new_elev / xd bname tinfo finfo e2)
  (if (and ent (_ent_alive ent) (numberp new_elev))
    (progn
      (setq xd (_get_tray_xdata ent)
            bname (_get_eff_name ent))
      (cond
        ((and xd (/= (nth 2 xd) ""))
         (setq e2 (+ (float new_elev) (- (float (nth 1 xd)) (float (nth 0 xd)))))
         (_set_tray_xdata ent new_elev e2 (nth 2 xd) (nth 3 xd) (nth 4 xd) (nth 5 xd))
        )
        ((setq tinfo (_parse_tray_full_info bname))
         (_set_tray_xdata ent new_elev new_elev (nth 2 tinfo) "STRAIGHT" (nth 0 tinfo) (nth 1 tinfo))
        )
        ((setq finfo (_parse_fitting_info bname))
         (_set_tray_xdata ent new_elev new_elev (strcase (nth 3 finfo)) (strcase (nth 0 finfo)) (nth 1 finfo) (nth 2 finfo))
        )
        (t
         (_set_tray_xdata ent new_elev new_elev "UNKNOWN" "BLOCK" 0.0 0.0)
        )
      )
    )
  )
)

;; Gắn XDATA cho phụ kiện vừa chèn
(defun _attach_fitting_xdata (ent btrname w1 w2 elev elev2 / finfo syst kind)
  (if (and ent (_ent_alive ent))
    (progn
      (setq finfo (_parse_fitting_info btrname)
            syst  (if finfo (strcase (nth 3 finfo)) "LADDER")
            kind  (if finfo (strcase (nth 0 finfo)) "FITTING"))
      (if (not (numberp elev))  (setq elev  (if (numberp *t4_cur_elev*) *t4_cur_elev* (atof *elev_val*))))
      (if (not (numberp elev2)) (setq elev2 elev))
      (_set_tray_xdata ent elev elev2 syst kind w1 (if (and (numberp w2) (> w2 0.0)) w2 w1))
    )
  )
)

;; --- 4. HÀM SINH BLOCK PHỤ KIỆN & VẼ MÁNG ---
(defun _set_dyn_props (ent prop_pairs / obj props p_name prop pair)
  (if (and ent (= (type ent) 'ENAME))
    (progn
      (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
      (if (and (not (vl-catch-all-error-p obj)) (vlax-property-available-p obj 'IsDynamicBlock) (= (vla-get-IsDynamicBlock obj) :vlax-true))
        (progn
          (setq props (vl-catch-all-apply 'vla-GetDynamicBlockProperties (list obj)))
          (if (not (vl-catch-all-error-p props))
            (progn
              (setq props (vl-catch-all-apply 'vlax-safearray->list (list (vlax-variant-value props))))
              (if (and (not (vl-catch-all-error-p props)) (vl-consp props))
                (foreach prop props
                  (setq p_name (vl-catch-all-apply 'vla-get-PropertyName (list prop)))
                  (if (and (not (vl-catch-all-error-p p_name)) (= (type p_name) 'STR))
                    (foreach pair prop_pairs
                      (if (member (strcase p_name) (car pair))
                        (vl-catch-all-apply 'vla-put-Value (list prop (vlax-make-variant (float (cdr pair)))))
                      )
                    )
                  )
                )
              )
            )
          )
          (vl-catch-all-apply 'vla-Update (list obj))
        )
      )
    )
  )
)

(defun _get_prefix (ttype) (cond ((= ttype "tray") "cabletray_") ((= ttype "ladder") "ladder_") ((= ttype "trunk") "trunk_") (t "cabletray_")))
(defun _make_btrname (src w1 w2) (if (and w2 (> w2 0) (/= (fix w1) (fix w2))) (strcat src "_" (rtos w1 2 0) "x" (rtos w2 2 0)) (strcat src "_" (rtos w1 2 0))))

(defun _insert_fitting_z (pt src_blk btrname ang_rad w1 w2 elev elev2 / filepath ent ss old_cmd new_e)
  (setq *stage* (strcat "_insert_fitting " (vl-princ-to-string src_blk)))
  (if (_valid_pt pt)
    (progn
      (setq pt (_pt_z pt (if (>= (length pt) 3) (caddr pt) 0.0))
            btrname (vl-string-translate " " "_" btrname)
            w2 (if (and w2 (> w2 0)) w2 w1))
      (if (not (tblsearch "BLOCK" btrname))
        (progn
          (setq filepath (strcat *tray_folder* src_blk ".dwg"))
          (if (_load_block_silent src_blk filepath)
            (if (entmake (list '(0 . "INSERT") (cons 2 src_blk) (cons 10 pt) '(50 . 0.0)))
              (progn
                (setq ent (entlast))
                (_set_dyn_props ent (list (cons '("WIDTH1" "DISTANCE1" "WIDTH" "W1" "W") w1) (cons '("WIDTH2" "DISTANCE2" "W2") w2)))
                (setq ss (ssadd ent) old_cmd (getvar "CMDECHO")) (setvar "CMDECHO" 0)
                (vl-cmdf "._-block" btrname "_non" pt ss "") (setvar "CMDECHO" old_cmd)
                (if (_ent_alive ent) (entdel ent))
              )
            )
            (princ (strcat "\nWarning: khong tim thay file " filepath))
          )
        )
      )
      (if (and (tblsearch "BLOCK" btrname)
               (entmake (list '(0 . "INSERT") (cons 2 btrname) (cons 10 pt) (cons 50 ang_rad))))
        (progn
          (setq new_e (entlast))
          (_attach_fitting_xdata new_e btrname w1 w2 elev elev2)
          new_e
        )
        nil
      )
    )
  )
)

(defun _insert_fitting (pt src_blk btrname ang_rad w1 w2)
  (_insert_fitting_z pt src_blk btrname ang_rad w1 w2
                     (if (numberp *t4_cur_elev*) *t4_cur_elev* (atof *elev_val*))
                     nil)
)
;; Chèn cặp cút chuyển cao độ (Up + Down hoặc Down + Up) tại tâm pt_center theo hướng ang_dir
;; - Lùi máng trước lại *ud_len* (250mm), chèn cút 1 tại p_in (hướng ang_dir)
;; - Chèn cút 2 tại p_out = pt_center + *ud_len* (hướng ang_dir + 180°)
;; - Trả về điểm p_out để tiếp tục vẽ máng ở cao độ mới
(defun _insert_ud_pair (pt_center ang_dir is_up wtr f_pref cur_elev new_elev base_z prev_p1 last_run_ents max_len syst t_pref src_tray
                        / k1 b1 k2 b2 p_in p_out e)
  (if is_up
    (setq k1 "elbowup"   b1 "up"   k2 "elbowdown" b2 "down")
    (setq k1 "elbowdown" b1 "down" k2 "elbowup"   b2 "up")
  )
  (setq p_in  (_pt_z (polar pt_center (+ ang_dir pi) *ud_len*) base_z)
        p_out (_pt_z (polar pt_center ang_dir *ud_len*) base_z))
  ;; Cắt lùi đoạn máng trước lại *ud_len* (250mm) nếu đủ dài
  (if (and prev_p1 (> (distance prev_p1 pt_center) (+ *ud_len* 10.0)))
    (progn
      (foreach e last_run_ents
        (if (_ent_alive e)
          (progn
            (_ensure_layer_ready (cdr (assoc 8 (entget e))))
            (entdel e)
          )
        )
      )
      (_draw_run prev_p1 p_in wtr max_len syst t_pref src_tray base_z)
    )
    (princ (strcat "\nDoan truoc ngan hon " (rtos *ud_len* 2 0) "mm -> giu nguyen doan truoc."))
  )
  ;; Cút 1: dịch tiến *ud_shift* (50mm) theo hướng đi, xoay 180° -> đầu X nằm [-50..+50], đuôi khớp p_in (-250mm)
  (_insert_fitting_z (_pt_z (polar pt_center ang_dir *ud_shift*) base_z)
                     (strcat f_pref k1) (_make_btrname (strcat f_pref b1) wtr wtr)
                     (_norm_ang (+ ang_dir pi)) wtr wtr cur_elev new_elev)
  ;; Cút 2: dịch lùi *ud_shift* (50mm) ngược hướng đi, giữ hướng ang_dir -> đầu X chồng khít [-50..+50], đuôi khớp p_out (+250mm)
  (_insert_fitting_z (_pt_z (polar pt_center (+ ang_dir pi) *ud_shift*) base_z)
                     (strcat f_pref k2) (_make_btrname (strcat f_pref b2) wtr wtr)
                     ang_dir wtr wtr new_elev new_elev)
  p_out
)


(defun _draw_run (p1 p2 wtr max_len syst t_pref src_blk base_z / t_len ang n_full r_len c_pt pt_insert b_name created ent ss old_cmd new_e cur_z)
  (setq *stage* "_draw_run")
  (setq created (list))
  (if (and (_valid_pt p1) (_valid_pt p2))
    (progn
      (setq t_len (distance p1 p2))
      (if (and (> t_len 10.0) (numberp max_len) (> max_len 10.0)) ;; [FIX 4] chan chia cho 0
        (progn
          (setq ang (angle p1 p2) n_full (fix (/ t_len max_len))
                r_len (float (fix (+ (- t_len (* n_full max_len)) 0.5))) ;; [FIX 4] lam tron mm: ten block (rtos 0) khop chieu dai that
                cur_z (if (numberp *t4_cur_elev*) *t4_cur_elev* (atof *elev_val*))
                c_pt p1)
          (repeat n_full
            (setq b_name (vl-string-translate " " "_" (strcat (strcase syst) "_W" (rtos wtr 2 0) "L" (rtos max_len 2 0))))
            (setq pt_insert (polar c_pt (- ang (/ pi 2.0)) (/ wtr 2.0)))

            (if (not (tblsearch "BLOCK" b_name))
              (progn
                (if (not (tblsearch "BLOCK" src_blk)) (_load_block_silent src_blk (strcat *tray_folder* src_blk ".dwg")))
                (if (entmake (list '(0 . "INSERT") (cons 2 src_blk) (cons 10 pt_insert) '(50 . 0.0)))
                  (progn
                    (setq ent (entlast))
                    (_set_dyn_props ent (list (cons '("DISTANCE1" "WIDTH") wtr) (cons '("DISTANCE2" "LENGTH") max_len)))
                    (setq ss (ssadd ent) old_cmd (getvar "CMDECHO")) (setvar "CMDECHO" 0)
                    (vl-cmdf "._-block" b_name "_non" pt_insert ss "") (setvar "CMDECHO" old_cmd)
                    (if (_ent_alive ent) (entdel ent))
                  )
                )
              )
            )
            (if (entmake (list '(0 . "INSERT") (cons 2 b_name) (cons 10 pt_insert) (cons 50 ang)))
              (progn
                (setq new_e (entlast))
                (_set_tray_xdata new_e cur_z cur_z syst "STRAIGHT" wtr max_len)
                (setq created (cons new_e created))
              )
            )
            (setq c_pt (polar c_pt ang max_len))
          )

          (if (> r_len 10.0)
            (progn
              (setq b_name (vl-string-translate " " "_" (strcat (strcase syst) "_W" (rtos wtr 2 0) "L" (rtos r_len 2 0))))
              (setq pt_insert (polar c_pt (- ang (/ pi 2.0)) (/ wtr 2.0)))

              (if (not (tblsearch "BLOCK" b_name))
                (progn
                  (if (not (tblsearch "BLOCK" src_blk)) (_load_block_silent src_blk (strcat *tray_folder* src_blk ".dwg")))
                  (if (entmake (list '(0 . "INSERT") (cons 2 src_blk) (cons 10 pt_insert) '(50 . 0.0)))
                    (progn
                      (setq ent (entlast))
                      (_set_dyn_props ent (list (cons '("DISTANCE1" "WIDTH") wtr) (cons '("DISTANCE2" "LENGTH") r_len)))
                      (setq ss (ssadd ent) old_cmd (getvar "CMDECHO")) (setvar "CMDECHO" 0)
                      (vl-cmdf "._-block" b_name "_non" pt_insert ss "") (setvar "CMDECHO" old_cmd)
                      (if (_ent_alive ent) (entdel ent))
                    )
                  )
                )
              )
              (if (entmake (list '(0 . "INSERT") (cons 2 b_name) (cons 10 pt_insert) (cons 50 ang)))
                (progn
                  (setq new_e (entlast))
                  (_set_tray_xdata new_e cur_z cur_z syst "STRAIGHT" wtr r_len)
                  (setq created (cons new_e created))
                )
              )
            )
          )
        )
      )
    )
  )
  created
)

;; --- 5. HÀM NHẬN DIỆN MÁNG TEE / CROSS / ĐẦU MÚT ---
(defun _ss_win (p_min p_max / r)
  (setq *stage* "_ss_win:ssget")
  (setq r (vl-catch-all-apply 'ssget (list "_C" (_xy p_min) (_xy p_max) '((0 . "INSERT")))))
  (cond
    ((vl-catch-all-error-p r) (princ (strcat "\n[ssget loi] " (vl-catch-all-error-message r))) nil)
    ((null r) nil)
    ((= (type r) 'PICKSET) r)
    (t (princ (strcat "\n[ssget tra ve kieu la] " (vl-princ-to-string (type r)))) nil)
  )
)

(defun _ss_list (ss / i l)
  (setq *stage* "_ss_list")
  (if (and ss (= (type ss) 'PICKSET))
    (progn (setq i 0)
      (while (< i (sslength ss)) (setq l (cons (ssname ss i) l) i (1+ i)))))
  l
)

;; win_d: nửa kích thước cửa sổ chọn (nên >= 500 để bắt được cả tâm máng khổ lớn)
;; perp_pad: khoảng đệm cho phép nằm ngoài mép máng (vd: 60 khi bắt đầu, 150 khi đâm vào máng)
(defun _find_tray_at_pt (pt ignore_ents win_d perp_pad / p_min p_max ss e bname info res dx dy proj perp best_perp e_p0 e_ang e_w e_len e_center_p0)
  (setq *stage* "_find_tray_at_pt")
  (if (_valid_pt pt)
    (progn
      (if (not (numberp win_d)) (setq win_d 500.0))
      (if (not (numberp perp_pad)) (setq perp_pad 100.0))
      (setq p_min (list (- (car pt) win_d) (- (cadr pt) win_d)) ;; [FIX 3] bo Z (ssget chi can XY)
            p_max (list (+ (car pt) win_d) (+ (cadr pt) win_d))
            ss (_ss_win p_min p_max) best_perp 1.0e9 res nil)
      (foreach e (_ss_list ss)
        (setq bname (_get_eff_name e))
        (setq *stage* (strcat "find:after eff_name " (vl-princ-to-string bname)))
        (if (and (not (_is_ignored e ignore_ents))
                 (or (not (numberp *t4_filter_elev*)) (_same_elev (_get_tray_elev e) *t4_filter_elev*))
                 (setq info (_parse_tray_full_info bname)))
          (progn
            (setq *stage* "find:geom1")
            (setq e_w (car info) e_len (cadr info) e_p0 (cdr (assoc 10 (entget e))) e_ang (_ent_ang (entget e)))
            (setq e_center_p0 (polar e_p0 (+ e_ang (/ pi 2.0)) (/ e_w 2.0)))
            (if (and (numberp e_w) (numberp e_len) (_valid_pt e_center_p0) (numberp e_ang))
              (progn
                (setq dx (- (car pt) (car e_center_p0)) dy (- (cadr pt) (cadr e_center_p0))
                      proj (+ (* dx (cos e_ang)) (* dy (sin e_ang)))
                      perp (abs (+ (* (- dx) (sin e_ang)) (* dy (cos e_ang)))))
                (if (and (<= perp (+ (/ e_w 2.0) perp_pad)) (>= proj -100.0) (<= proj (+ e_len 100.0)) (< perp best_perp))
                  (setq res (list e e_center_p0 e_ang e_w e_len proj perp info) best_perp perp)
                )
              )
            )
          )
        )
      )
    )
  )
  res
)

;; Tìm máng bị đoạn p1->p2 cắt ngang hoàn toàn (p1, p2 nằm 2 phía máng, đủ chỗ cho cút 2 bên)
(defun _find_crossed_tray (p1 p2 ang ignore_ents d req_type / p_min p_max ss e bname info res e_p0 e_ang e_w e_len c0 nx ny s1 s2 tt int_pt proj d_deg lim z win_pad)
  (setq *stage* "_find_crossed_tray")
  (if (and (_valid_pt p1) (_valid_pt p2) (> (distance p1 p2) 1.0))
    (progn
      (setq z (if (>= (length p1) 3) (caddr p1) 0.0)
            win_pad (max d 500.0)
            p_min (list (- (min (car p1) (car p2)) win_pad) (- (min (cadr p1) (cadr p2)) win_pad))
            p_max (list (+ (max (car p1) (car p2)) win_pad) (+ (max (cadr p1) (cadr p2)) win_pad))
            ss (_ss_win p_min p_max) res nil)
      (foreach e (_ss_list ss)
        (setq bname (_get_eff_name e))
        (if (and (not res) (not (_is_ignored e ignore_ents))
                 (or (not (numberp *t4_filter_elev*)) (_same_elev (_get_tray_elev e) *t4_filter_elev*))
                 (setq info (_parse_tray_full_info bname)))
          ;; LỌC CÙNG LOẠI MÁNG (nếu req_type được truyền vào)
          (if (or (null req_type) (= (strcase (nth 2 info)) (strcase req_type)))
            (progn
              (setq e_w (car info) e_len (cadr info) e_p0 (cdr (assoc 10 (entget e))) e_ang (_ent_ang (entget e)))
              (setq c0 (polar e_p0 (+ e_ang (/ pi 2.0)) (/ e_w 2.0)))
              (setq d_deg (abs (rtd (_norm_ang (- ang e_ang)))))
              (if (and (>= d_deg 80.0) (<= d_deg 100.0))
                (progn
                  (setq nx (- (sin e_ang)) ny (cos e_ang)
                        s1 (+ (* (- (car p1) (car c0)) nx) (* (- (cadr p1) (cadr c0)) ny))
                        s2 (+ (* (- (car p2) (car c0)) nx) (* (- (cadr p2) (cadr c0)) ny))
                        lim (+ (/ e_w 2.0) d))
                  (if (and (< (* s1 s2) 0.0) (>= (abs s1) (- lim 1.0)) (>= (abs s2) (- lim 1.0)))
                    (progn
                      (setq tt (/ s1 (- s1 s2))
                            int_pt (list (+ (car p1) (* tt (- (car p2) (car p1)))) (+ (cadr p1) (* tt (- (cadr p2) (cadr p1)))) z)
                            proj (+ (* (- (car int_pt) (car c0)) (cos e_ang)) (* (- (cadr int_pt) (cadr c0)) (sin e_ang))))
                      (if (and (> proj 50.0) (< proj (- e_len 50.0)))
                        (setq res (list e int_pt e_ang e_w e_len info))
                      )
                    )
                  )
                )
              )
            )
          )
        )
      )
    )
  )
  res
)

(defun _split_tray (ent p_int gap_prev gap_next / ed info ew elen ep0 eang syst t_pref src base_z e_center_p0 proj p_cut1 p_cut2 p_end *t4_cur_elev*)
  (setq *stage* "_split_tray")
  (if (and ent (setq info (_parse_tray_full_info (_get_eff_name ent))))
    (progn
      (setq ew (car info) elen (cadr info) syst (nth 2 info) t_pref (nth 3 info) src (nth 4 info)
            ed (entget ent) ep0 (cdr (assoc 10 ed)) eang (_ent_ang ed)
            base_z (if (>= (length ep0) 3) (caddr ep0) 0.0)
            *t4_cur_elev* (_get_tray_elev ent))
      (setq e_center_p0 (polar ep0 (+ eang (/ pi 2.0)) (/ ew 2.0)))
      (if (and (_valid_pt p_int) (_valid_pt e_center_p0) (numberp ew) (numberp elen) (numberp eang))
        (progn
          (setq proj (+ (* (- (car p_int) (car e_center_p0)) (cos eang)) (* (- (cadr p_int) (cadr e_center_p0)) (sin eang))))
          (setq p_cut1 (polar e_center_p0 eang (- proj gap_prev))
                p_cut2 (polar e_center_p0 eang (+ proj gap_next))
                p_end  (polar e_center_p0 eang elen))
          (_ensure_layer_ready (cdr (assoc 8 ed)))
          (if (_ent_alive ent) (entdel ent))
          ;; Kiểm tra độ dài dương thật sự để không vẽ đoạn ngược khi gần đầu máng
          (if (> (- proj gap_prev) 10.0)
            (_draw_run_on_layer e_center_p0 p_cut1 ew (atof *stdt_len*) syst t_pref src base_z (cdr (assoc 8 ed))) ;; [FIX 5] giu layer goc
          )
          (if (> (- elen (+ proj gap_next)) 10.0)
            (_draw_run_on_layer p_cut2 p_end ew (atof *stdt_len*) syst t_pref src base_z (cdr (assoc 8 ed)))
          )
        )
      )
    )
  )
)

;; =========================================================================
;; [FIX 14] CAT / SUA CAC MANG LAN CAN NAM TRONG VUNG PHU KIEN TEE / CROSS
;; Truoc day chi mang duoc chon (1 doan) bi cat. Gio moi mang khac (doan lien ke cung tuyen,
;; mang song song sat ben...) co tim mang nam trong vung phu kien cung bi cat va ve lai.
;; =========================================================================

;; Vung can chiem cua phu kien theo toa do cuc bo (x doc huong rot, y huong nhanh):
;; moi vung = (x_min x_max y_min y_max). Khop voi _get_fitting_ports (sb1, sb2).
(defun _fitting_cut_rects (ftype w1 w2 / sb1 sb2 hw)
  (setq sb1 (+ (/ w2 2.0) 150.0)
        sb2 (+ (/ w1 2.0) 150.0)
        hw  (/ w1 2.0))
  (cond
    ((= ftype "tee")
     (list (list (- sb1) sb1 (- hw) hw)
           (list (- sb1) sb1 0.0 sb2)))
    ((= ftype "cross")
     (list (list (- sb1) sb1 (- hw) hw)
           (list (- sb1) sb1 (- sb2) sb2)))
    ((= ftype "elbow90") ;; [FIX 15] cut 90: canh 1 theo rot, canh 2 theo rot+90
     (list (list 0.0 sb2 (- hw) hw 0.0)
           (list 0.0 sb2 (- hw) hw (/ pi 2.0))))
    ((= ftype "elbow45") ;; [FIX 15] cut 45: canh 1 theo rot, canh 2 theo rot+135
     (list (list 0.0 (+ hw 100.0) (- hw) hw 0.0)
           (list 0.0 (+ hw 100.0) (- hw) hw (* 0.75 pi))))
    (t nil)
  )
)

;; Cat doan thang tham so s trong [smin,smax] boi dai A + B*s thuoc [lo,hi]
(defun _slab (a b lo hi smin smax / s1 s2 tmp)
  (if (< (abs b) 1.0e-9)
    (if (and (>= a lo) (<= a hi)) (list smin smax) nil)
    (progn
      (setq s1 (/ (- lo a) b) s2 (/ (- hi a) b))
      (if (> s1 s2) (setq tmp s1 s1 s2 s2 tmp))
      (setq smin (max smin s1) smax (min smax s2))
      (if (< smin smax) (list smin smax) nil)
    )
  )
)

;; Khoang (s1 s2) doc tim mang (goc c0, huong e_ang, dai elen) nam trong 1 vung chu nhat cua phu kien
(defun _clip_seg_rect (c0 e_ang elen pt rot rect / ux uy vx vy tx ty dx dy r rr)
  (setq rr (+ rot (if (nth 4 rect) (nth 4 rect) 0.0)) ux (cos rr) uy (sin rr) vx (- uy) vy ux
        tx (cos e_ang) ty (sin e_ang)
        dx (- (car c0) (car pt)) dy (- (cadr c0) (cadr pt))
        r  (_slab (+ (* dx ux) (* dy uy)) (+ (* tx ux) (* ty uy)) (nth 0 rect) (nth 1 rect) 0.0 elen))
  (if r
    (setq r (_slab (+ (* dx vx) (* dy vy)) (+ (* tx vx) (* ty vy)) (nth 2 rect) (nth 3 rect) (car r) (cadr r)))
  )
  r
)

(defun _merge_intervals (lst / out cur iv)
  (setq lst (vl-sort lst (function (lambda (a b) (< (car a) (car b))))))
  (foreach iv lst
    (if (and cur (<= (car iv) (+ (cadr cur) 1.0)))
      (setq cur (list (car cur) (max (cadr cur) (cadr iv))))
      (progn (if cur (setq out (cons cur out))) (setq cur iv))
    )
  )
  (if cur (setq out (cons cur out)))
  (reverse out)
)

;; Cat bo phan mang nam trong vung phu kien (tai pt, goc rot) o TAT CA cac mang khac (tru ignore_ents)
;; va ve lai cac doan con lai (giu layer, be rong, loai mang). Tra ve so mang da sua.
(defun _cut_neighbor_trays (pt rot ftype w1 w2 ignore_ents
                            / rects pz ref_elev cnt item e c0 e_ang e_w e_len info lay ivs rc iv cuts pos z e_elev *t4_cur_elev*)
  (setq cnt 0
        rects (_fitting_cut_rects ftype w1 w2)
        pz (if (>= (length pt) 3) (caddr pt) 0.0)
        ref_elev (if (numberp *t4_filter_elev*) *t4_filter_elev* pz))
  (if rects
    (foreach item (_collect_all_trays)
      (setq e (nth 0 item) c0 (nth 1 item) e_ang (nth 3 item) e_w (nth 4 item)
            e_len (nth 5 item) info (nth 6 item) lay (nth 7 item)
            z (if (>= (length c0) 3) (caddr c0) 0.0)
            e_elev (_get_tray_elev e))
      (if (and (not (_is_ignored e ignore_ents)) (_ent_alive e) (_same_elev e_elev ref_elev))
        (progn
          (setq ivs (list))
          (foreach rc rects
            (setq iv (_clip_seg_rect c0 e_ang e_len pt rot rc))
            (if (and iv (> (- (cadr iv) (car iv)) 5.0)) (setq ivs (cons iv ivs)))
          )
          (if ivs
            (progn
              (setq cuts (_merge_intervals ivs) pos 0.0 *t4_cur_elev* e_elev)
              (_ensure_layer_ready lay)
              (entdel e)
              (foreach iv cuts
                (if (> (- (car iv) pos) 10.0)
                  (_draw_run_on_layer (polar c0 e_ang pos) (polar c0 e_ang (car iv)) e_w (atof *stdt_len*)
                                      (nth 2 info) (nth 3 info) (nth 4 info) z lay))
                (setq pos (cadr iv))
              )
              (if (> (- e_len pos) 10.0)
                (_draw_run_on_layer (polar c0 e_ang pos) (polar c0 e_ang e_len) e_w (atof *stdt_len*)
                                    (nth 2 info) (nth 3 info) (nth 4 info) z lay))
              (setq cnt (1+ cnt))
            )
          )
        )
      )
    )
  )
  (if (> cnt 0) (princ (strcat "\nDa cat/sua them " (itoa cnt) " mang lan can nam trong vung phu kien.")))
  cnt
)


;; =========================================================================
;; [UPGRADE] NHẬN DIỆN & NÂNG CẤP PHỤ KIỆN: CÚT 90 -> TÊ, TÊ -> CHỮ THẬP
;; =========================================================================

;; Tìm phụ kiện (elbow90 / tee) gần điểm pt nhất trên cùng cao độ Z
;; Trả về: (list ent f_pt f_rot finfo lay) hoặc nil
(defun _find_fitting_at_pt (pt win_d / p_min p_max ss e bname finfo ed f_pt f_rot lay best best_d d pz fz ref_elev)
  (if (_valid_pt pt)
    (progn
      (if (not (numberp win_d)) (setq win_d 350.0))
      (setq pz       (if (>= (length pt) 3) (caddr pt) 0.0)
            ref_elev (if (numberp *t4_filter_elev*) *t4_filter_elev* pz)
            p_min (list (- (car pt) win_d) (- (cadr pt) win_d))
            p_max (list (+ (car pt) win_d) (+ (cadr pt) win_d))
            ss    (_ss_win p_min p_max)
            best  nil best_d 1.0e9)
      (foreach e (_ss_list ss)
        (if (_ent_alive e)
          (progn
            (setq bname (_get_eff_name e)
                  finfo (_parse_fitting_info bname))
            (if (and finfo (member (nth 0 finfo) '("elbow90" "tee")))
              (progn
                (setq ed   (entget e)
                      f_pt (cdr (assoc 10 ed))
                      fz   (if (>= (length f_pt) 3) (caddr f_pt) 0.0)
                      d    (distance (_xy pt) (_xy f_pt)))
                (if (and (_same_elev (_get_tray_elev e) ref_elev)
                         (<= d (+ (/ (max (nth 1 finfo) (nth 2 finfo)) 2.0) 180.0))
                         (< d best_d))
                  (setq best_d d
                        f_rot (_ent_ang ed)
                        lay   (cdr (assoc 8 ed))
                        best  (list e (_pt_z f_pt fz) f_rot finfo lay))
                )
              )
            )
          )
        )
      )
      best
    )
    nil
  )
)

;; Kiểm tra hướng đi ra (out_dir) có trùng mặt kín của elbow90 / tee không (sai số <= 25°)
;; Trả về: (list new_ftype new_rot exact_out_dir sb_out port_w new_w1 new_w2) hoặc nil
(defun _upgrade_fitting_info (finfo f_rot out_dir / ftype w1 w2 d1 d2 d3)
  (setq ftype (nth 0 finfo) w1 (nth 1 finfo) w2 (nth 2 finfo))
  (cond
    ;; CÚT 90 (mở hướng f_rot và f_rot+90) -> nâng cấp thành TÊ
    ((= ftype "elbow90")
     (setq d1 (_norm_ang (+ f_rot pi))            ;; ngược chiều cổng 1
           d2 (_norm_ang (- f_rot (/ pi 2.0))))   ;; ngược chiều cổng 2
     (cond
       ((<= (abs (rtd (_norm_ang (- out_dir d1)))) 25.0)
        (list "tee" f_rot d1 (+ (/ w1 2.0) 150.0) w1 w1 w1))
       ((<= (abs (rtd (_norm_ang (- out_dir d2)))) 25.0)
        (list "tee" d2 d2 (+ (/ w1 2.0) 150.0) w1 w1 w1))
       (t nil)
     )
    )
    ;; TÊ (mở hướng f_rot, f_rot+180, f_rot+90) -> nâng cấp thành CHỮ THẬP
    ((= ftype "tee")
     (setq d3 (_norm_ang (- f_rot (/ pi 2.0))))   ;; ngược chiều nhánh Tê
     (if (<= (abs (rtd (_norm_ang (- out_dir d3)))) 25.0)
       (list "cross" f_rot d3 (+ (/ w1 2.0) 150.0) w2 w1 w2)
       nil
     )
    )
    (t nil)
  )
)

;; --- 6. LỆNH CHÍNH T4 ---
(defun c:t4 ( / *error* snapped perp_start f_hit f_upg f_ent f_pt f_rot f_info f_lay f_pref_h new_ft new_rot out_dir sb_out port_w nw1 nw2 port_pt fit_start_done min_need p_chk
                cur_elev new_elev ud_kind ud_btr f_elev e_elev s_hit_any
                acapp acdoc old_cmd old_os old_att old_polar dcl_file dcl_id f loop pt_start pt_end base_z wtr max_len syst t_pref f_pref
                ang prev_ang prev_p1 draw_p1 draw_p2 last_run_ents ignore_now undo_mark src_tray
                new_w d_deg fit_str sb_old sb_new fit_ang elb_info cross_info e e_ent p_int e_ang e_w elen ep0 ep_end proj proj_start proj_int
                sb_cross_m sb_cross_b sb_tee_m sb_tee_b
                e_end s_hit s_info e_info hit_raw pt_snap conn_done np w_old gap_in center dir_ang off cont_w rot side
                end_tol is_near_start is_near_end target_dir turn_diff turn_deg p_end_target p_red p_trim p_perp raw_ang p_new e_z e_lay skip_seg)
  (setq acapp (vlax-get-acad-object) acdoc (vla-get-ActiveDocument acapp)
        old_cmd (getvar "CMDECHO") old_os (getvar "OSMODE") old_att (getvar "ATTREQ")
        old_polar (list (getvar "AUTOSNAP") (getvar "POLARANG") (getvar "POLARMODE") (getvar "POLARADDANG") (getvar "ORTHOMODE")))
  (setvar "CMDECHO" 0) (setvar "ATTREQ" 0)

  (defun *error* (msg)
    (_apply_polar_snap nil nil old_polar)
    (if undo_mark (progn (vl-catch-all-apply 'vla-EndUndoMark (list acdoc)) (setq undo_mark nil)))
    (setq *t4_filter_elev* nil)
    (setvar "CMDECHO" old_cmd) (setvar "OSMODE" old_os) (setvar "ATTREQ" old_att)
    (if (and msg (= (type msg) 'STR) (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\nError: " msg " [stage: " (vl-princ-to-string *stage*) "]"))
    )
    (princ)
  )

  (setq dcl_file (vl-filename-mktemp "tray.dcl") f (open dcl_file "w"))
  (write-line "traySet : dialog { label = \"Cable tray Settings\"; : radio_row { key = \"type_radio\"; : radio_button { label = \"Ladder\"; key = \"ladder\"; } : radio_button { label = \"Tray\"; key = \"tray\"; } : radio_button { label = \"Trunk\"; key = \"trunk\"; } } : row { : edit_box { label = \"Width (mm):\"; key = \"wtr\"; } } : row { : edit_box { label = \"Std Length (mm):\"; key = \"std_len\"; } } : row { : edit_box { label = \"Elevation Z (mm):\"; key = \"elev\"; } } : toggle { label = \"Auto Snap (45/90)\"; key = \"auto_snap\"; } : errtile { key = \"error\"; } ok_cancel; }" f)
  (close f)
  (setq dcl_id (load_dialog dcl_file)) (new_dialog "traySet" dcl_id)
  (set_tile "wtr" *wt_val*) (set_tile "std_len" *stdt_len*) (set_tile "elev" *elev_val*)
  (set_tile "auto_snap" (if *auto_snap* "1" "0"))
  (cond ((= *tray_type* "ladder") (set_tile "ladder" "1")) ((= *tray_type* "tray") (set_tile "tray" "1")) (t (set_tile "trunk" "1")))
  ;; [FIX 6] chi dong hop thoai khi Width > 0, Std Length > 10 va Elevation hop le
  (action_tile "accept"
    (strcat
      "(if (and (> (atof (get_tile \"wtr\")) 0.0) (> (atof (get_tile \"std_len\")) 10.0) (numberp (distof (get_tile \"elev\") 2))) "
      "(progn (setq *wt_val* (get_tile \"wtr\") *stdt_len* (get_tile \"std_len\") *elev_val* (get_tile \"elev\") *auto_snap* (= (get_tile \"auto_snap\") \"1\")) "
      "(cond ((= (get_tile \"ladder\") \"1\") (setq *tray_type* \"ladder\")) ((= (get_tile \"tray\") \"1\") (setq *tray_type* \"tray\")) (t (setq *tray_type* \"trunk\"))) "
      "(done_dialog 1)) "
      "(set_tile \"error\" \"Width > 0, Std Length > 10 va Elevation phai la so (mm)\"))"))

  (if (= (start_dialog) 1)
    (progn
      ;; Kiểm tra & bỏ đóng băng/mở khóa Layer 0 và mở khóa Layer hiện hành
      (_prepare_layers)

      (setq wtr (atof *wt_val*) max_len (atof *stdt_len*) syst (strcase *tray_type*)
            cur_elev (float (atof *elev_val*))
            *t4_cur_elev* cur_elev
            *t4_filter_elev* cur_elev
            f_pref (_get_prefix *tray_type*)
            t_pref (cond ((= *tray_type* "ladder") "LAD") ((= *tray_type* "tray") "TRY") (t "TRK")))
      (setq src_tray (cond ((= *tray_type* "ladder") "laddertemp") ((= *tray_type* "tray") "traytemp") (t "trunkingtemp")))

      (if (not (_load_block_silent src_tray (strcat *tray_folder* src_tray ".dwg")))
        (princ (strcat "\nWarning: Base block " src_tray ".dwg not found in " *tray_folder*))
      )

      (setq pt_start (vl-catch-all-apply 'getpoint (list "\nSelect starting point: ")))
      (if (and pt_start (vl-consp pt_start))
        (progn
          (setq base_z (if (>= (length pt_start) 3) (caddr pt_start) 0.0))
          (setq pt_start (_pt_z pt_start base_z))

          (if (not (_valid_pt pt_start))
            (princ "\nError: Invalid starting point.")
            (progn
              (vla-StartUndoMark acdoc) (setq undo_mark T loop T prev_ang nil last_run_ents (list))

              (while loop
                ;; Cập nhật tia Polar Tracking theo góc ống trước (nếu Auto Snap bật)
                (_apply_polar_snap prev_ang *auto_snap* old_polar)
                (setq *t4_cur_elev* cur_elev *t4_filter_elev* cur_elev)
                (initget "Z Up Down Reducer Tee Cross Width Snap Newstart")
                (setq pt_end (vl-catch-all-apply 'getpoint
                               (list pt_start
                                     (strcat "\nNext point (Z:" (rtos cur_elev 2 0) " | Snap:" (if *auto_snap* "ON" "OFF")
                                             ") or [Z/Up/Down/Reducer/Tee/Cross/Width/Snap/Newstart] <Exit>: "))))

                (cond
                  ((vl-catch-all-error-p pt_end) (setq loop nil))
                  ((null pt_end) (setq loop nil))

                  ((= (type pt_end) 'STR)
                   (cond
                     ((= pt_end "Snap")
                      (setq *auto_snap* (not *auto_snap*))
                      (_apply_polar_snap prev_ang *auto_snap* old_polar)
                      (princ (strcat "\nAuto Snap (45/90): " (if *auto_snap* "ON" "OFF")))
                     )
                     ((= pt_end "Newstart")
                      (setq np (vl-catch-all-apply 'getpoint (list "\nSelect new starting point: ")))
                      (if (and np (vl-consp np) (_valid_pt np)) (setq pt_start (_pt_z np base_z) prev_ang nil last_run_ents (list))))
                     ((member pt_end '("Width" "Reducer"))
                      (setq new_w (getreal (strcat "\nEnter new width W (Current: " (rtos wtr 2 0) "): ")))
                      (if (and new_w (numberp new_w) (> new_w 0) (/= new_w wtr))
                        (progn
                          (if (and prev_ang (numberp prev_ang) (_valid_pt pt_start))
                            (progn
                              (setvar "OSMODE" 0)
                              (_insert_fitting pt_start (strcat f_pref "reducer") (_make_btrname (strcat f_pref "reducer") wtr new_w) prev_ang wtr new_w)
                              (setq pt_start (polar pt_start prev_ang *reducer_len*) prev_p1 pt_start)
                              (setvar "OSMODE" old_os)
                            )
                          )
                          (setq wtr new_w *wt_val* (rtos wtr 2 0) last_run_ents (list))
                        )
                      )
                     )
                     ((member pt_end '("Tee" "Cross"))
                      (if (and prev_ang (numberp prev_ang) (_valid_pt pt_start))
                        (progn
                          (setq *stage* "main:manual-junction")
                          (setq w_old wtr center pt_start)
                          (setq new_w (getreal (strcat "\nWidth of next branch <" (rtos w_old 2 0) ">: ")))
                          (if (not (and new_w (numberp new_w) (> new_w 0.0))) (setq new_w w_old))
                          (if (= pt_end "Tee")
                            (progn (initget "Left Right") (setq side (getkword "\nBranch side [Left/Right] <Left>: ")))
                            (progn (initget "Left Right Forward") (setq side (getkword "\nContinue direction [Left/Right/Forward] <Left>: ")))
                          )
                          (if (not side) (setq side "Left"))
                          (setvar "OSMODE" 0)
                          (setq gap_in (+ (/ new_w 2.0) 150.0))
                          (if (and prev_p1 (> (distance prev_p1 center) (+ gap_in 10.0)))
                            (progn
                              (foreach e last_run_ents (if (_ent_alive e) (entdel e)))
                              (_draw_run prev_p1 (polar center (+ prev_ang pi) gap_in) w_old max_len syst t_pref src_tray base_z)
                            )
                            (princ "\nDoan truoc qua ngan, khong cat lai duoc.")
                          )
                          (if (= pt_end "Tee")
                            (progn
                              (setq rot (if (= side "Right") (_norm_ang (+ prev_ang pi)) prev_ang))
                              (_insert_fitting center (strcat f_pref "tee") (_make_btrname (strcat f_pref "tee") w_old new_w) rot w_old new_w)
                            )
                            (_insert_fitting center (strcat f_pref "cross") (_make_btrname (strcat f_pref "cross") w_old new_w) prev_ang w_old new_w)
                          )
                          (_cut_neighbor_trays center (if (and (= pt_end "Tee") (= side "Right")) (_norm_ang (+ prev_ang pi)) prev_ang) (if (= pt_end "Tee") "tee" "cross") w_old new_w last_run_ents) ;; [FIX 14]
                          (cond
                            ((= side "Forward") (setq dir_ang prev_ang off (+ (/ new_w 2.0) 150.0) cont_w w_old))
                            ((= side "Right")   (setq dir_ang (_norm_ang (- prev_ang (/ pi 2.0))) off (+ (/ w_old 2.0) 150.0) cont_w new_w))
                            (t                  (setq dir_ang (_norm_ang (+ prev_ang (/ pi 2.0))) off (+ (/ w_old 2.0) 150.0) cont_w new_w))
                          )
                          (setq pt_start (_pt_z (polar center dir_ang off) base_z) prev_ang dir_ang prev_p1 pt_start last_run_ents (list) wtr cont_w *wt_val* (rtos wtr 2 0))
                          (setvar "OSMODE" old_os)
                        )
                        (princ "\nDraw at least one segment first!")
                      )
                     )
                     ((= pt_end "Z")
                      (setq new_elev (getreal (strcat "\nNhap cao do moi (mm) <" (rtos cur_elev 2 0) ">: ")))
                      (if (and new_elev (numberp new_elev))
                        (if (not (_same_elev new_elev cur_elev))
                          (progn
                            (if (and prev_ang (numberp prev_ang) (_valid_pt pt_start))
                              (progn
                                (setvar "OSMODE" 0)
                                (setq pt_start (_insert_ud_pair pt_start prev_ang (> new_elev cur_elev) wtr f_pref cur_elev new_elev base_z prev_p1 last_run_ents max_len syst t_pref src_tray))
                                (setvar "OSMODE" old_os)
                                (princ (strcat "\nDa chen cum " (if (> new_elev cur_elev) "UP + DOWN" "DOWN + UP")
                                               " (W" (rtos wtr 2 0) ", lui moi ben " (rtos *ud_len* 2 0) "mm): Z "
                                               (rtos cur_elev 2 0) " -> " (rtos new_elev 2 0) " mm (dH="
                                               (rtos (abs (- new_elev cur_elev)) 2 0) " mm)."))
                                (setq prev_ang nil prev_p1 pt_start last_run_ents (list))
                              )
                              (princ (strcat "\nDa chuyen cao do ve: Z = " (rtos new_elev 2 0) " mm."))
                            )
                            (setq cur_elev (float new_elev)
                                  *elev_val* (rtos cur_elev 2 0)
                                  *t4_cur_elev* cur_elev
                                  *t4_filter_elev* cur_elev)
                          )
                          (princ "\nCao do moi trung voi cao do hien tai.")
                        )
                      )
                     )
                     ((member pt_end '("Up" "Down"))
                      (if (and prev_ang (numberp prev_ang) (_valid_pt pt_start))
                        (progn
                          (setq new_elev (getreal (strcat "\nNhap cao do dich (mm) <Giu nguyen " (rtos cur_elev 2 0) ">: ")))
                          (if (not (numberp new_elev)) (setq new_elev cur_elev))
                          (setvar "OSMODE" 0)
                          (setq pt_start (_insert_ud_pair pt_start prev_ang (= pt_end "Up") wtr f_pref cur_elev new_elev base_z prev_p1 last_run_ents max_len syst t_pref src_tray))
                          (setvar "OSMODE" old_os)
                          (setq cur_elev (float new_elev)
                                *elev_val* (rtos cur_elev 2 0)
                                *t4_cur_elev* cur_elev
                                *t4_filter_elev* cur_elev
                                prev_ang nil prev_p1 pt_start last_run_ents (list))
                          (princ (strcat "\nDa chen cum " (if (= pt_end "Up") "UP + DOWN" "DOWN + UP")
                                         " (lui moi ben " (rtos *ud_len* 2 0) "mm) -> Z=" (rtos cur_elev 2 0) " mm."))
                        )
                        (princ "\nDraw at least one segment first!")
                      )
                     )
                   )
                  )

                  ((and (vl-consp pt_end) (_valid_pt pt_end) (> (distance pt_start pt_end) 1.0))
                   (setvar "OSMODE" 0) (setq *stage* "main:S-start")
                   (setq pt_end (_pt_z pt_end base_z) conn_done nil ignore_now last_run_ents s_hit nil skip_seg nil fit_start_done nil)

                   ;; --- S0. ĐIỂM ĐẦU NẰM TRÊN CÚT 90 HOẶC TÊ -> NÂNG CẤP THÀNH TÊ / CHỮ THẬP ---
                   (if (not prev_ang)
                     (progn
                       (setq f_hit (_find_fitting_at_pt pt_start (max 350.0 (+ (/ wtr 2.0) 150.0))))
                       (if f_hit
                         (progn
                           (setq *stage* "main:S0-fitting"
                                 f_ent  (nth 0 f_hit) f_pt   (nth 1 f_hit) f_rot (nth 2 f_hit)
                                 f_info (nth 3 f_hit) f_lay  (nth 4 f_hit)
                                 f_upg  (_upgrade_fitting_info f_info f_rot (angle f_pt pt_end)))
                           (if f_upg
                             (progn
                               (setq new_ft   (nth 0 f_upg) new_rot (nth 1 f_upg) out_dir (nth 2 f_upg)
                                     sb_out   (nth 3 f_upg) port_w  (nth 4 f_upg)
                                     nw1      (nth 5 f_upg) nw2     (nth 6 f_upg)
                                     f_pref_h (nth 4 f_info)
                                     min_need (+ sb_out (if (/= (fix wtr) (fix port_w)) *reducer_len* 0.0) 10.0))
                               (if (> (distance f_pt pt_end) min_need)
                                 (progn
                                   (setq port_pt (_pt_z (polar f_pt out_dir sb_out) base_z))
                                   (_ensure_layer_ready f_lay)
                                   (if (_insert_fitting_on_layer f_pt (strcat f_pref_h new_ft)
                                         (_make_btrname (strcat f_pref_h new_ft) nw1 nw2) new_rot nw1 nw2 f_lay)
                                     (if (_ent_alive f_ent) (entdel f_ent))
                                   )
                                   (setq pt_start f_pt
                                         pt_end   (_pt_z (polar f_pt out_dir (distance f_pt pt_end)) base_z)
                                         fit_start_done T)
                                   ;; Khác kích thước -> tự chèn côn thu ở miệng nhánh mới
                                   (if (/= (fix wtr) (fix port_w))
                                     (progn
                                       (_insert_fitting port_pt (strcat f_pref_h "reducer")
                                         (_make_btrname (strcat f_pref_h "reducer") port_w wtr) out_dir port_w wtr)
                                       (setq draw_p1 (_pt_z (polar port_pt out_dir *reducer_len*) base_z))
                                       (princ (strcat "\nDa nang cap thanh " (strcase new_ft) " + chen Reducer " (rtos port_w 2 0) "x" (rtos wtr 2 0)))
                                     )
                                     (progn
                                       (setq draw_p1 port_pt)
                                       (princ (strcat "\nDa nang cap phu kien thanh " (strcase new_ft)))
                                     )
                                   )
                                 )
                                 (progn
                                   (princ "\nDoan ve qua ngan de nang cap phu kien (keo xa hon).")
                                   (setq skip_seg T)
                                 )
                               )
                             )
                           )
                         )
                       )
                     )
                   )

                   ;; --- S. ĐIỂM ĐẦU NẰM TRÊN MÁNG CÓ SẴN (vẽ tiếp / rẽ nhánh từ máng) ---
                   (if (and (not prev_ang) (not fit_start_done) (not skip_seg))
                     (progn
                       (setq s_hit (_find_tray_at_pt pt_start nil (max 500.0 wtr) 60.0))
                       ;; Nếu không gặp máng cùng cao độ, kiểm tra nối tiếp từ đầu mút máng khác cao độ để tự nhận cao độ
                       (if (not s_hit)
                         (progn
                           (setq *t4_filter_elev* nil
                                 s_hit_any (_find_tray_at_pt pt_start nil (max 500.0 wtr) 60.0)
                                 *t4_filter_elev* cur_elev)
                           (if (and s_hit_any
                                    (or (>= (nth 5 s_hit_any) (- (nth 4 s_hit_any) 80.0))
                                        (<= (nth 5 s_hit_any) 80.0)))
                             (setq s_hit s_hit_any)
                           )
                         )
                       )
                       (if s_hit
                         (progn
                           (setq *stage* "main:S-hit")
                           (setq e_ent (car s_hit) ep0 (cadr s_hit) e_ang (caddr s_hit) e_w (cadddr s_hit) elen (nth 4 s_hit) proj (nth 5 s_hit) s_info (nth 7 s_hit))
                           (cond
                             ;; (1) Điểm đầu ở ĐẦU CUỐI máng -> nối tiếp
                             ((or (>= proj (- elen 80.0)) (<= proj 80.0))
                              (if (>= proj (- elen 80.0))
                                (setq prev_ang e_ang prev_p1 ep0 pt_start (polar ep0 e_ang elen))
                                (setq prev_ang (_norm_ang (+ e_ang pi)) prev_p1 (polar ep0 e_ang elen) pt_start ep0)
                              )
                              (setq *stage* "main:S-case1")
                              (setq last_run_ents (list e_ent) ignore_now last_run_ents
                                    wtr e_w *wt_val* (rtos wtr 2 0)
                                    syst (strcase (nth 2 s_info)) t_pref (nth 3 s_info) src_tray (nth 4 s_info)
                                    f_pref (_get_prefix (strcase (nth 2 s_info) T)))
                              (if (>= (length ep0) 3) (setq base_z (caddr ep0)))
                              (setq cur_elev (_get_tray_elev e_ent)
                                    *elev_val* (rtos cur_elev 2 0)
                                    *t4_cur_elev* cur_elev
                                    *t4_filter_elev* cur_elev)
                              (setq pt_start (_pt_z pt_start base_z) pt_end (_pt_z pt_end base_z))
                              (princ (strcat "\nNoi tiep tu mang co san, W=" (rtos wtr 2 0) ", Z=" (rtos cur_elev 2 0)))
                             )
                             ;; (2) Điểm đầu ở GIỮA máng -> rẽ Tee ra ngoài
                             (t
                              (setq *stage* "main:S-tee")
                              (setq raw_ang (angle pt_start pt_end)
                                    d_deg (abs (rtd (_norm_ang (- raw_ang e_ang))))
                                    sb_tee_m (+ (/ wtr 2.0) 150.0)
                                    sb_tee_b (+ (/ e_w 2.0) 150.0)
                                    p_int (_pt_z (polar ep0 e_ang proj) base_z))
                              (if (and (>= d_deg 50.0) (<= d_deg 130.0) (> (distance p_int pt_end) (+ sb_tee_b 10.0))) ;; [FIX 13]
                                (progn
                                  ;; Căn chuẩn vuông góc 90° so với máng chính khi ra Tee
                                  (setq ang (if (> (_norm_ang (- raw_ang e_ang)) 0.0)
                                              (_norm_ang (+ e_ang (/ pi 2.0)))
                                              (_norm_ang (- e_ang (/ pi 2.0)))))
                                  (setq pt_end (_pt_z (polar p_int ang (distance p_int pt_end)) base_z))
                                  (setq fit_ang (if (> (_norm_ang (- ang e_ang)) 0.0) e_ang (_norm_ang (+ e_ang pi))))
                                  (_insert_fitting p_int (strcat f_pref "tee") (_make_btrname (strcat f_pref "tee") e_w wtr) fit_ang e_w wtr)
                                  (_cut_neighbor_trays p_int fit_ang "tee" e_w wtr (cons e_ent ignore_now)) ;; [FIX 14]
                                  (_split_tray e_ent p_int sb_tee_m sb_tee_m)
                                  (setq pt_start p_int draw_p1 (polar p_int ang sb_tee_b) ignore_now (cons e_ent ignore_now))
                                )
                                (progn (princ "\nDiem dau tren mang nhung khong du vuong goc (50-130 do) -> xoay gan 90 do de ra Tee.") (setq skip_seg T)) ;; [FIX 9]
                              )
                             )
                           )
                         )
                       )
                     )
                   )

;; --- S2. AUTO SNAP GÓC 45/90 & CĂN CHUẨN KHI ĐÂM VÀO MÁNG CÓ SẴN ---
                   (setq *stage* "main:snap"
                         snapped nil
                         hit_raw (_find_tray_at_pt pt_end ignore_now (max 500.0 wtr) 80.0))
                   (if hit_raw
                     (progn
                       (setq e_ent (car hit_raw) ep0 (cadr hit_raw) e_ang (caddr hit_raw)
                             e_w (cadddr hit_raw) elen (nth 4 hit_raw) proj (nth 5 hit_raw)
                             end_tol (min 80.0 (* 0.25 elen))
                             is_near_start (<= proj end_tol)
                             is_near_end   (>= proj (- elen end_tol))
                             raw_ang (angle pt_start pt_end)
                             d_deg (abs (rtd (_norm_ang (- raw_ang e_ang))))
                             perp_start (abs (+ (* (- (car ep0) (car pt_start)) (sin e_ang))
                                                (* (- (cadr pt_start) (cadr ep0)) (cos e_ang)))))
                       (cond
                         ;; 1) Chạm GIỮA máng ở góc 50..130° -> chiếu pt_start vuông góc xuống tim máng
                         ((and (not is_near_start) (not is_near_end) (>= d_deg 50.0) (<= d_deg 130.0))
                          (setq proj_start (+ (* (- (car pt_start) (car ep0)) (cos e_ang))
                                              (* (- (cadr pt_start) (cadr ep0)) (sin e_ang))))
                          (if (and (> proj_start end_tol) (< proj_start (- elen end_tol)))
                            (setq pt_end (_pt_z (polar ep0 e_ang proj_start) base_z)
                                  snapped T)
                          )
                         )
                         ;; 2) Chạm ĐẦU MÚT máng -> căn góc 0° / 45° / 90° theo hướng máng có sẵn
                         ((or is_near_start is_near_end)
                          (setq target_dir   (if is_near_start e_ang (_norm_ang (+ e_ang pi)))
                                p_end_target (_pt_z (if is_near_start ep0 (polar ep0 e_ang elen)) base_z)
                                turn_diff    (_norm_ang (- target_dir raw_ang))
                                turn_deg     (abs (rtd turn_diff)))
                          (cond
                            ;; Chỉ hút thẳng vào đầu mút khi pt_start thực sự đồng trục với máng đích
                            ((and (<= turn_deg 12.0) (<= perp_start 15.0))
                             (setq pt_end p_end_target snapped T)
                            )
                            ;; Rẽ 45° hoặc 90° vào đầu mút
                            ((and (> turn_deg 12.0) (<= turn_deg 112.5))
                             (setq ang (if (>= turn_deg 67.5)
                                         (if (> turn_diff 0.0) (_norm_ang (- target_dir (/ pi 2.0))) (_norm_ang (+ target_dir (/ pi 2.0))))
                                         (if (> turn_diff 0.0) (_norm_ang (- target_dir (/ pi 4.0))) (_norm_ang (+ target_dir (/ pi 4.0))))))
                             (setq p_int (inters (_xy pt_start) (_xy (polar pt_start ang 1000.0)) (_xy ep0) (_xy (polar ep0 e_ang 1000.0)) nil))
                             (if (and p_int (> (distance pt_start p_int) 1.0)
                                      (> (+ (* (- (car p_int) (car pt_start)) (cos ang)) (* (- (cadr p_int) (cadr pt_start)) (sin ang))) 1.0))
                               (setq pt_end (_pt_z p_int base_z) snapped T)
                             )
                            )
                          )
                         )
                       )
                     )
                   )
                   ;; Nếu chưa bắt dính vào máng có sẵn -> luôn áp dụng Auto Snap 45/90 (trừ khi đã khóa hướng từ phụ kiện ở S0)
                   (if (and (not snapped) (not fit_start_done) *auto_snap*)
                     (setq pt_end (_snap_pt_to_angles pt_start pt_end (if (numberp prev_ang) prev_ang 0.0) (numberp prev_ang)))
                   )

                   (setq ang (angle pt_start pt_end))
                   (if (and (not fit_start_done)
                            (not (and s_hit (not (or (>= (nth 5 s_hit) (- (nth 4 s_hit) 80.0)) (<= (nth 5 s_hit) 80.0))) draw_p1)))
                     (setq draw_p1 pt_start)
                   )
                   (setq draw_p2 pt_end)

                   (if (and (not skip_seg) (> (distance draw_p1 draw_p2) 1.0))
                     (progn
                       ;; --- A. KHÚC CUA (ĐÃ SỬA GÓC CÚT 45 CHUẨN) ---
                       (setq *stage* "main:A")
                       (if (and prev_ang (numberp prev_ang))
                         (progn
                           (setq elb_info (_calc_elbow_info prev_ang ang wtr))
                           (if elb_info
                             (progn
                               (setq fit_str (car elb_info) sb_old (cadr elb_info) sb_new (cadr elb_info) fit_ang (caddr elb_info))
;; [FIX 8] chi cat/ve lai doan truoc khi no du dai hon khoang cut; neu khong thi giu nguyen, tranh ve nguoc
						(if (and prev_p1 (> (- (distance prev_p1 pt_start) sb_old) 10.0))
							(progn
                               (if (and last_run_ents (vl-consp last_run_ents))
                                 (foreach e last_run_ents
                                   (if (_ent_alive e)
                                     (progn
                                       (_ensure_layer_ready (cdr (assoc 8 (entget e))))
                                       (entdel e)
                                     )
                                   )
                                 )
                               )
                               (setq ignore_now (append (_draw_run prev_p1 (polar pt_start (+ prev_ang pi) sb_old) wtr max_len syst t_pref src_tray base_z) ignore_now))
							)
								(princ "\nDoan truoc ngan hon khoang cach cut -> se cat them cac doan ke can trong vung cut.")
						)
                               (_insert_fitting pt_start (strcat f_pref fit_str) (_make_btrname (strcat f_pref fit_str) wtr wtr) fit_ang wtr wtr)
                               (_cut_neighbor_trays pt_start fit_ang fit_str wtr wtr nil) ;; [FIX 15]
                               (setq draw_p1 (polar pt_start ang sb_new))
                             )
                           )
                         )
                       )

					;; --- B. CROSS ---
                       (setq *stage* "main:B")
                       ;; Truyền thêm biến syst vào để lọc máng cùng loại
                       (setq cross_info (_find_crossed_tray draw_p1 draw_p2 ang ignore_now 150.0 syst))
                       (if cross_info
                         (progn
                           (setq e_ent (car cross_info) p_int (cadr cross_info) e_ang (caddr cross_info) e_w (cadddr cross_info)
                                 sb_cross_m (+ (/ wtr 2.0) 150.0) sb_cross_b (+ (/ e_w 2.0) 150.0))
                           (if (and (_valid_pt p_int) (numberp e_ang) (numberp e_w))
                             (progn
                               ;; Bật tùy chọn hỏi Yes/No
                               (initget "Yes No")
                               (if (not (= (getkword "\nPhat hien cat qua mang CUNG LOAI, chen Cross khong? [Yes/No] <Yes>: ") "No"))
                                 (progn
                                   (_insert_fitting p_int (strcat f_pref "cross") (_make_btrname (strcat f_pref "cross") e_w wtr) e_ang e_w wtr)
                                   (_cut_neighbor_trays p_int e_ang "cross" e_w wtr (cons e_ent ignore_now)) ;; [FIX 14]
                                   (_split_tray e_ent p_int sb_cross_m sb_cross_m)
                                   (setq ignore_now (append (_draw_run draw_p1 (polar p_int (+ ang pi) sb_cross_b) wtr max_len syst t_pref src_tray base_z) ignore_now))
                                   (setq draw_p1 (polar p_int ang sb_cross_b))
                                 )
                               )
                             )
                           )
                         )
                       )

                       ;; --- C0. ĐÂM VÀO MẶT KÍN CỦA CÚT 90 HOẶC TÊ -> NÂNG CẤP THÀNH TÊ / CHỮ THẬP ---
                       (setq *stage* "main:C0")
                       (setq f_hit (_find_fitting_at_pt draw_p2 (max 350.0 (+ (/ wtr 2.0) 150.0))))
                       (if f_hit
                         (progn
                           (setq f_ent  (nth 0 f_hit) f_pt   (nth 1 f_hit) f_rot (nth 2 f_hit)
                                 f_info (nth 3 f_hit) f_lay  (nth 4 f_hit)
                                 f_upg  (_upgrade_fitting_info f_info f_rot (_norm_ang (+ ang pi))))
                           (if f_upg
                             (progn
                               (setq new_ft   (nth 0 f_upg) new_rot (nth 1 f_upg) out_dir (nth 2 f_upg)
                                     sb_out   (nth 3 f_upg) port_w  (nth 4 f_upg)
                                     nw1      (nth 5 f_upg) nw2     (nth 6 f_upg)
                                     f_pref_h (nth 4 f_info)
                                     port_pt  (_pt_z (polar f_pt out_dir sb_out) base_z)
                                     p_chk    (if (/= (fix wtr) (fix port_w))
                                                (_pt_z (polar port_pt out_dir *reducer_len*) base_z)
                                                port_pt))
                               ;; Kiểm tra đủ chiều dài và thẳng hướng trước khi thay thế phụ kiện
                               (if (and (> (distance draw_p1 p_chk) 10.0)
                                        (< (abs (_norm_ang (- (angle draw_p1 p_chk) ang))) 0.18))
                                 (progn
                                   (_ensure_layer_ready f_lay)
                                   (if (_insert_fitting_on_layer f_pt (strcat f_pref_h new_ft)
                                         (_make_btrname (strcat f_pref_h new_ft) nw1 nw2) new_rot nw1 nw2 f_lay)
                                     (if (_ent_alive f_ent) (entdel f_ent))
                                   )
                                   (if (/= (fix wtr) (fix port_w))
                                     (progn
                                       (_insert_fitting p_chk (strcat f_pref_h "reducer")
                                         (_make_btrname (strcat f_pref_h "reducer") wtr port_w) (_norm_ang (+ out_dir pi)) wtr port_w)
                                       (setq draw_p2 p_chk conn_done T)
                                       (princ (strcat "\nDa nang cap thanh " (strcase new_ft) " + chen Reducer " (rtos wtr 2 0) "x" (rtos port_w 2 0)))
                                     )
                                     (progn
                                       (setq draw_p2 port_pt conn_done T)
                                       (princ (strcat "\nDa nang cap phu kien thanh " (strcase new_ft)))
                                     )
                                   )
                                 )
                                 (princ "\nDoan ve qua ngan hoac lech truc so voi phu kien -> chua nang cap.")
                               )
                             )
                           )
                         )
                       )

                       ;; --- C. VẼ TỪ NGOÀI VÀO MÁNG CÓ SẴN (TEE GIỮA MÁNG HOẶC NỐI ĐẦU MÚT) ---
                       (setq *stage* "main:C")
                       (if (not conn_done)
                         (setq e_end (_find_tray_at_pt draw_p2 ignore_now (max 500.0 wtr) 150.0))
                         (setq e_end nil)
                       )
                       (if e_end
                         (progn
                           (setq e_ent (car e_end) ep0 (cadr e_end) e_ang (caddr e_end) e_w (cadddr e_end)
                                 elen (nth 4 e_end) proj (nth 5 e_end) e_info (nth 7 e_end)
                                 e_lay (cdr (assoc 8 (entget e_ent))) ;; [FIX 5] layer goc cua mang co san
                                 ep_end (polar ep0 e_ang elen)
                                 e_z (if (>= (length ep0) 3) (caddr ep0) base_z)
                                 end_tol (min 80.0 (* 0.25 elen))
                                 is_near_start (<= proj end_tol)
                                 is_near_end   (>= proj (- elen end_tol)))
                           (cond
                             ;; C1. ĐÂM VÀO ĐẦU MÚT MÁNG CÓ SẴN (Nối thẳng / Reducer / Elbow 45 / Elbow 90)
                             ((or is_near_start is_near_end)
                              (setq target_dir (if is_near_start e_ang (_norm_ang (+ e_ang pi)))
                                    p_end_target (_pt_z (if is_near_start ep0 ep_end) base_z)
                                    turn_diff (_norm_ang (- target_dir ang))
                                    turn_deg (abs (rtd turn_diff)))
                              (cond
                                ;; C1a. Nối thẳng vào đầu mút (chỉ nối khi đồng trục <= 15mm)
                                ((and (<= turn_deg 12.0)
                                      (<= (abs (+ (* (- (car ep0) (car draw_p1)) (sin e_ang))
                                                  (* (- (cadr draw_p1) (cadr ep0)) (cos e_ang)))) 15.0))
                                 (if (< (abs (- wtr e_w)) 1.0)
                                   (progn
                                     (setq draw_p2 p_end_target conn_done T)
                                     (princ "\nDa noi thang vao dau mut mang co san.")
                                   )
                                   (progn
                                     ;; Khác bề rộng -> tự chèn côn thu (Reducer)
                                     (setq p_red (_pt_z (polar p_end_target (+ target_dir pi) *reducer_len*) base_z))
                                     (if (and (> (distance draw_p1 p_red) 1.0) (< (abs (_norm_ang (- (angle draw_p1 p_red) ang))) 0.25))
                                       (progn
                                         (_insert_fitting p_red (strcat f_pref "reducer") (_make_btrname (strcat f_pref "reducer") wtr e_w) target_dir wtr e_w)
                                         (setq draw_p2 p_red conn_done T)
                                         (princ (strcat "\nDa noi vao dau mut mang co san bang Reducer " (rtos wtr 2 0) "x" (rtos e_w 2 0)))
                                       )
                                       (princ "\nDoan ve qua ngan de chen Reducer vao dau mut mang co san.")
                                     )
                                   )
                                 )
                                )
                                ;; C1b. Nối góc 90° hoặc 45° vào đầu mút
                                ((not (_calc_elbow_info ang target_dir wtr)) ;; [FIX 13]
                                 (princ "\nGoc noi vao dau mut khong phai 45/90 do -> chua chen cut, hay chon lai diem."))
                                ((setq elb_info (_calc_elbow_info ang target_dir wtr))
                                 (if (< (abs (- wtr e_w)) 1.0)
                                   (progn
                                     (setq fit_str (car elb_info) sb_new (cadr elb_info) fit_ang (caddr elb_info)
                                           p_int (inters (_xy draw_p1) (_xy draw_p2) (_xy ep0) (_xy ep_end) nil)
                                           p_int (if p_int (_pt_z p_int base_z) p_end_target)
                                           proj_int (+ (* (- (car p_int) (car ep0)) (cos e_ang))
                                                       (* (- (cadr p_int) (cadr ep0)) (sin e_ang)))
                                           p_new (_pt_z (polar p_int (+ ang pi) sb_new) base_z))
                                     (if (and (> (distance draw_p1 p_new) 1.0) (< (abs (_norm_ang (- (angle draw_p1 p_new) ang))) 0.2))
                                       (if is_near_start
                                         (if (and (>= proj_int (- (+ sb_new 200.0))) (> (- elen (+ proj_int sb_new)) 10.0))
                                           (progn
                                             (setq p_trim (_pt_z (polar p_int e_ang sb_new) e_z))
                                             (if (_ent_alive e_ent)
                                               (progn
                                                 (_ensure_layer_ready (cdr (assoc 8 (entget e_ent))))
                                                 (entdel e_ent)
                                               )
                                             )
                                             (_draw_run_on_layer p_trim ep_end e_w (atof *stdt_len*) (nth 2 e_info) (nth 3 e_info) (nth 4 e_info) e_z e_lay)
                                             (_insert_fitting p_int (strcat f_pref fit_str) (_make_btrname (strcat f_pref fit_str) wtr wtr) fit_ang wtr wtr)
                                             (setq draw_p2 p_new conn_done T)
                                           )
                                           (if (>= proj_int (- (+ sb_new 200.0)))
                                             (progn ;; [FIX 15] mang co san ngan hon khoang cut -> cat ca cac doan ke can
                                               (_insert_fitting p_int (strcat f_pref fit_str) (_make_btrname (strcat f_pref fit_str) wtr wtr) fit_ang wtr wtr)
                                               (_cut_neighbor_trays p_int fit_ang fit_str wtr wtr nil)
                                               (setq draw_p2 p_new conn_done T))
                                             (princ "\nMang co san qua ngan / cut qua xa dau mut."))
                                         )
                                         (if (and (<= proj_int (+ elen sb_new 200.0)) (> (- proj_int sb_new) 10.0))
                                           (progn
                                             (setq p_trim (_pt_z (polar p_int (+ e_ang pi) sb_new) e_z))
                                             (if (_ent_alive e_ent)
                                               (progn
                                                 (_ensure_layer_ready (cdr (assoc 8 (entget e_ent))))
                                                 (entdel e_ent)
                                               )
                                             )
                                             (_draw_run_on_layer ep0 p_trim e_w (atof *stdt_len*) (nth 2 e_info) (nth 3 e_info) (nth 4 e_info) e_z e_lay)
                                             (_insert_fitting p_int (strcat f_pref fit_str) (_make_btrname (strcat f_pref fit_str) wtr wtr) fit_ang wtr wtr)
                                             (setq draw_p2 p_new conn_done T)
                                           )
                                           (if (<= proj_int (+ elen sb_new 200.0))
                                             (progn ;; [FIX 15] mang co san ngan hon khoang cut -> cat ca cac doan ke can
                                               (_insert_fitting p_int (strcat f_pref fit_str) (_make_btrname (strcat f_pref fit_str) wtr wtr) fit_ang wtr wtr)
                                               (_cut_neighbor_trays p_int fit_ang fit_str wtr wtr nil)
                                               (setq draw_p2 p_new conn_done T))
                                             (princ "\nMang co san qua ngan / cut qua xa dau mut."))
                                         )
                                       )
                                       (princ "\nDoan ve qua ngan de chen cut vao dau mut mang co san.")
                                     )
                                   )
                                   (princ "\nCham dau mut mang khac be rong -> dung lenh Reducer hoac doi Width bang mang cu.")
                                 )
                                )
                              )
                             )

                             ;; C2. ĐÂM VÀO GIỮA MÁNG CÓ SẴN -> TEE
                             (t
                              (setq d_deg (abs (rtd (_norm_ang (- ang e_ang)))))
                              (if (and (>= d_deg 80.0) (<= d_deg 100.0))
                                (progn
                                  (setq p_int (inters (_xy draw_p1) (_xy draw_p2) (_xy ep0) (_xy ep_end) nil)
                                        p_int (if p_int (_pt_z p_int base_z) (_pt_z (polar ep0 e_ang proj) base_z))
                                        sb_tee_m (+ (/ wtr 2.0) 150.0)
                                        sb_tee_b (+ (/ e_w 2.0) 150.0)
                                        ;; Khóa góc Tee chuẩn theo e_ang của máng có sẵn
                                        fit_ang (if (> (_norm_ang (- ang e_ang)) 0.0) (_norm_ang (+ e_ang pi)) e_ang)
                                        p_new (_pt_z (polar p_int (+ ang pi) sb_tee_b) base_z))
                                  (if (and (> (distance draw_p1 p_new) 1.0) (< (abs (_norm_ang (- (angle draw_p1 p_new) ang))) 0.15))
                                    (progn
                                      (_insert_fitting p_int (strcat f_pref "tee") (_make_btrname (strcat f_pref "tee") e_w wtr) fit_ang e_w wtr)
                                      (_cut_neighbor_trays p_int fit_ang "tee" e_w wtr (cons e_ent ignore_now)) ;; [FIX 14]
                                      (_split_tray e_ent p_int sb_tee_m sb_tee_m)
                                      (setq draw_p2 p_new conn_done T)
                                    )
                                  )
                                )
                                (princ "\nCham giua mang co san nhung khong vuong goc (80-100 do) -> xoay gan 90 do de ra Tee.")
                              )
                             )
                           )
                         )
                       )

                       ;; --- D. VẼ ---
                       (setq *stage* "main:D")
                       (if (and (_valid_pt draw_p1) (_valid_pt draw_p2) (> (distance draw_p1 draw_p2) 1.0))
                         (progn
                           (setq last_run_ents (_draw_run draw_p1 draw_p2 wtr max_len syst t_pref src_tray base_z))
                           (setq prev_p1 draw_p1 pt_start pt_end prev_ang ang)
                         )
                       )
                     )
                   )
                   (setq draw_p1 nil)
                   (setvar "OSMODE" old_os)

                   ;; Nhánh đã nối vào máng có sẵn (Tee / đầu mút) -> kết thúc nhánh, hỏi điểm bắt đầu mới
                   (if conn_done
                     (progn
                       (setq prev_ang nil last_run_ents (list))
                       (_apply_polar_snap nil *auto_snap* old_polar)
                       (setq np (vl-catch-all-apply 'getpoint (list "\nSelect new starting point <Exit>: ")))
                       (if (and np (vl-consp np) (_valid_pt np)) (setq pt_start (_pt_z np base_z)) (setq loop nil))
                     )
                   )
                  )
                )
              )
              (*error* nil)
            )
          )
        )
      )
    )
  )
  (if dcl_id (unload_dialog dcl_id)) (vl-file-delete dcl_file)
  (*error* nil) ;; [FIX 7] luon khoi phuc CMDECHO/ATTREQ/OSMODE/Polar du thoat o buoc nao
  (princ)
)

;; =========================================================================
;; PHẦN 7: CHỈNH VỊ TRÍ & THAY ĐỔI KÍCH THƯỚC PHỤ KIỆN / MÁNG (T4E / T4M / T4S)
;; =========================================================================

(defun _set_ent_layer (ent lay / ed)
  (if (and ent lay (_ent_alive ent) (setq ed (entget ent)))
    (entmod (subst (cons 8 lay) (assoc 8 ed) ed))
  )
)

(defun _insert_fitting_on_layer_z (pt src_blk btrname ang_rad w1 w2 lay elev elev2 / new_e)
  (if (setq new_e (_insert_fitting_z pt src_blk btrname ang_rad w1 w2 elev elev2))
    (progn
      (_set_ent_layer new_e lay)
      new_e
    )
    nil
  )
)

(defun _insert_fitting_on_layer (pt src_blk btrname ang_rad w1 w2 lay / new_e)
  (_insert_fitting_on_layer_z pt src_blk btrname ang_rad w1 w2 lay
                              (if (numberp *t4_cur_elev*) *t4_cur_elev* (atof *elev_val*))
                              nil)
)

(defun _draw_run_on_layer (p1 p2 wtr max_len syst t_pref src_blk base_z lay / ents e)
  (setq ents (_draw_run p1 p2 wtr max_len syst t_pref src_blk base_z))
  (foreach e ents (_set_ent_layer e lay))
  ents
)

;; Nhận diện block phụ kiện từ tên block:
;; VD: ladder_tee_500x300, cabletray_elbow45_400, trunk_reducer_500x300, ladder_up_500
;; Trả về: (list ftype w1 w2 ttype f_pref src_blk) hoặc nil
(defun _parse_fitting_info (bname / lo f_pref ttype rest pos_u raw_type dim_str pos_x w1 w2 ftype)
  (if (and bname (= (type bname) 'STR))
    (progn
      (setq lo (strcase bname T))
      (cond
        ((wcmatch lo "cabletray_*") (setq f_pref "cabletray_" ttype "tray"   rest (substr lo 11)))
        ((wcmatch lo "ladder_*")    (setq f_pref "ladder_"    ttype "ladder" rest (substr lo 8)))
        ((wcmatch lo "trunk_*")     (setq f_pref "trunk_"     ttype "trunk"  rest (substr lo 7)))
      )
      (if (and rest (setq pos_u (vl-string-search "_" rest)))
        (progn
          (setq raw_type (substr rest 1 pos_u)
                dim_str  (substr rest (+ pos_u 2)))
          (setq ftype
            (cond
              ((= raw_type "elbow90")   "elbow90")
              ((= raw_type "elbow45")   "elbow45")
              ((= raw_type "tee")       "tee")
              ((= raw_type "cross")     "cross")
              ((= raw_type "reducer")   "reducer")
              ((or (= raw_type "up") (= raw_type "elbowup"))     "elbowup")
              ((or (= raw_type "down") (= raw_type "elbowdown")) "elbowdown")
              (t nil)
            )
          )
          (if ftype
            (progn
              (if (setq pos_x (vl-string-search "x" dim_str))
                (setq w1 (atof (substr dim_str 1 pos_x))
                      w2 (atof (substr dim_str (+ pos_x 2))))
                (setq w1 (atof dim_str)
                      w2 w1)
              )
              (if (and (> w1 0.0) (> w2 0.0))
                (list ftype w1 w2 ttype f_pref (strcat f_pref ftype))
                nil
              )
            )
          )
        )
      )
    )
  )
)

;; Danh sách cổng kết nối của từng loại phụ kiện:
;; Mỗi cổng = (list port_pt out_dir sb_dist role w_val)
(defun _get_fitting_ports (pt rot ftype w1 w2 / z sb1 sb2 d1 d2 d3 d4)
  (setq z (if (>= (length pt) 3) (caddr pt) 0.0)
        pt (_pt_z pt z))
  (cond
    ((= ftype "elbow90")
     (setq sb1 (+ (/ w1 2.0) 150.0)
           d1 (_norm_ang rot)
           d2 (_norm_ang (+ rot (/ pi 2.0))))
     (list
       (list (_pt_z (polar pt d1 sb1) z) d1 sb1 "W1" w1)
       (list (_pt_z (polar pt d2 sb1) z) d2 sb1 "W1" w1)
     )
    )
    ((= ftype "elbow45")
     (setq sb1 (+ (/ w1 2.0) 100.0)
           d1 (_norm_ang rot)
           d2 (_norm_ang (+ rot (* 0.75 pi))))
     (list
       (list (_pt_z (polar pt d1 sb1) z) d1 sb1 "W1" w1)
       (list (_pt_z (polar pt d2 sb1) z) d2 sb1 "W1" w1)
     )
    )
    ((= ftype "tee")
     (setq sb1 (+ (/ w2 2.0) 150.0)
           sb2 (+ (/ w1 2.0) 150.0)
           d1 (_norm_ang rot)
           d2 (_norm_ang (+ rot pi))
           d3 (_norm_ang (+ rot (/ pi 2.0))))
     (list
       (list (_pt_z (polar pt d1 sb1) z) d1 sb1 "W1" w1)
       (list (_pt_z (polar pt d2 sb1) z) d2 sb1 "W1" w1)
       (list (_pt_z (polar pt d3 sb2) z) d3 sb2 "W2" w2)
     )
    )
    ((= ftype "cross")
     (setq sb1 (+ (/ w2 2.0) 150.0)
           sb2 (+ (/ w1 2.0) 150.0)
           d1 (_norm_ang rot)
           d2 (_norm_ang (+ rot pi))
           d3 (_norm_ang (+ rot (/ pi 2.0)))
           d4 (_norm_ang (- rot (/ pi 2.0))))
     (list
       (list (_pt_z (polar pt d1 sb1) z) d1 sb1 "W1" w1)
       (list (_pt_z (polar pt d2 sb1) z) d2 sb1 "W1" w1)
       (list (_pt_z (polar pt d3 sb2) z) d3 sb2 "W2" w2)
       (list (_pt_z (polar pt d4 sb2) z) d4 sb2 "W2" w2)
     )
    )
    ((= ftype "reducer")
     (setq d1 (_norm_ang (+ rot pi))
           d2 (_norm_ang rot))
     (list
       (list pt d1 0.0 "W1" w1)
       (list (_pt_z (polar pt d2 *reducer_len*) z) d2 *reducer_len* "W2" w2)
     )
    )
    ((or (= ftype "elbowup") (= ftype "elbowdown"))
     (setq d1 (_norm_ang (+ rot pi)))
     (list (list pt d1 0.0 "W1" w1))
    )
    (t nil)
  )
)

;; Quét toàn bộ máng thẳng trong không gian hiện hành (không bị lỗi khi zoom sát phụ kiện)
;; Trả về danh sách: (list ent c0 c1 e_ang e_w e_len info lay)
(defun _collect_all_trays ( / ss i e ed bname info e_w e_len ep0 e_ang z c0 c1 lay res)
  (setq ss (vl-catch-all-apply 'ssget
             (list "_X" (list '(0 . "INSERT")
                              '(2 . "LADDER_W*,TRAY_W*,TRUNK_W*,ladder_w*,tray_w*,trunk_w*")
                              (cons 410 (getvar "CTAB")))))
        res (list))
  (if (and ss (= (type ss) 'PICKSET))
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq e (ssname ss i) i (1+ i))
        (if (_ent_alive e)
          (progn
            (setq bname (_get_eff_name e))
            (if (setq info (_parse_tray_full_info bname))
              (progn
                (setq ed (entget e)
                      e_w (car info) e_len (cadr info)
                      ep0 (cdr (assoc 10 ed))
                      e_ang (_ent_ang ed)
                      lay (cdr (assoc 8 ed))
                      z (if (>= (length ep0) 3) (caddr ep0) 0.0)
                      c0 (_pt_z (polar ep0 (+ e_ang (/ pi 2.0)) (/ e_w 2.0)) z)
                      c1 (_pt_z (polar c0 e_ang e_len) z))
                (setq res (cons (list e c0 c1 e_ang e_w e_len info lay) res))
              )
            )
          )
        )
      )
    )
  )
  res
)

;; Quét toàn bộ phụ kiện trong không gian hiện hành
;; Trả về danh sách: (list ent pt rot finfo lay)
(defun _collect_all_fittings ( / ss i e ed bname finfo pt rot lay res)
  (setq ss (vl-catch-all-apply 'ssget
             (list "_X" (list '(0 . "INSERT")
                              '(2 . "cabletray_*,ladder_*,trunk_*,CABLETRAY_*,LADDER_*,TRUNK_*,`*U*")
                              (cons 410 (getvar "CTAB")))))
        res (list))
  (if (and ss (= (type ss) 'PICKSET))
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq e (ssname ss i) i (1+ i))
        (if (_ent_alive e)
          (progn
            (setq bname (_get_eff_name e))
            (if (setq finfo (_parse_fitting_info bname))
              (progn
                (setq ed  (entget e)
                      pt  (cdr (assoc 10 ed))
                      rot (_ent_ang ed)
                      lay (cdr (assoc 8 ed)))
                (setq res (cons (list e pt rot finfo lay) res))
              )
            )
          )
        )
      )
    )
  )
  res
)

;; Tìm phụ kiện gắn ở đầu mút máng (end_pt, hướng tray_in_dir đi vào trong máng)
;; Trả về: (list f_ent f_pt f_rot f_info f_lay p_idx role) hoặc nil
(defun _find_fitting_at_tray_end (end_pt tray_in_dir tray_typ tray_w all_fittings
                                  / best best_score f f_ent f_pt f_rot f_info f_lay f_z e_z ref_elev
                                    ports idx p port_pt out_dir role w_val dx dy d_par d_perp score)
  (setq best nil best_score 1.0e9
        e_z (if (>= (length end_pt) 3) (caddr end_pt) 0.0)
        ref_elev (if (numberp *t4_filter_elev*) *t4_filter_elev* e_z))
  (foreach f all_fittings
    (setq f_ent  (nth 0 f)
          f_pt   (nth 1 f)
          f_rot  (nth 2 f)
          f_info (nth 3 f)
          f_lay  (nth 4 f)
          f_z    (if (>= (length f_pt) 3) (caddr f_pt) 0.0))
    (if (and (= (strcase (nth 3 f_info)) (strcase tray_typ))
             (_same_elev (_get_tray_elev f_ent) ref_elev))
      (progn
        (setq ports (_get_fitting_ports f_pt f_rot (nth 0 f_info) (nth 1 f_info) (nth 2 f_info))
              idx   0)
        (while (< idx (length ports))
          (setq p       (nth idx ports)
                port_pt (nth 0 p)
                out_dir (nth 1 p)
                role    (nth 3 p)
                w_val   (nth 4 p))
          (if (<= (abs (rtd (_norm_ang (- out_dir tray_in_dir)))) 5.0)
            (progn
              (setq dx     (- (car end_pt) (car port_pt))
                    dy     (- (cadr end_pt) (cadr port_pt))
                    d_par  (+ (* dx (cos out_dir)) (* dy (sin out_dir)))
                    d_perp (abs (+ (* (- dx) (sin out_dir)) (* dy (cos out_dir)))))
              (if (and (<= d_perp 25.0) (>= d_par -30.0) (<= d_par 65.0))
                (progn
                  (setq score (+ (abs d_par) (* 2.0 d_perp)
                                 (if (and tray_w (> (abs (- w_val tray_w)) 5.0)) 50.0 0.0)))
                  (if (< score best_score)
                    (setq best_score score
                          best (list f_ent f_pt f_rot f_info f_lay idx role))
                  )
                )
              )
            )
          )
          (setq idx (1+ idx))
        )
      )
    )
  )
  best
)

;; Lần theo chuỗi các đoạn máng thẳng nối tiếp nhau xuất phát từ (port_pt, out_dir)
;; Trả về: (list chain_ents p_far w_chain info_chain lay_chain) hoặc nil
(defun _trace_tray_chain (port_pt out_dir exp_w all_trays used_ents / ux uy best best_score item e c0 c1 e_ang e_w near_p far_p dx dy d_par d_perp score
                                                                     chain_ents cur_far w_chain info_chain lay_chain typ_chain keep_go next_it best_d d_gap)
  (setq ux (cos out_dir) uy (sin out_dir) best nil best_score 1.0e9)
  (foreach item all_trays
    (setq e (nth 0 item) c0 (nth 1 item) c1 (nth 2 item) e_ang (nth 3 item) e_w (nth 4 item))
    (if (and (not (member e used_ents))
             (or (not (numberp *t4_filter_elev*)) (_same_elev (_get_tray_elev e) *t4_filter_elev*)))
      (progn
        (setq near_p nil far_p nil)
        (cond
          ((<= (abs (rtd (_norm_ang (- e_ang out_dir)))) 5.0)
           (setq near_p c0 far_p c1))
          ((<= (abs (rtd (_norm_ang (- (+ e_ang pi) out_dir)))) 5.0)
           (setq near_p c1 far_p c0))
        )
        (if near_p
          (progn
            (setq dx (- (car near_p) (car port_pt))
                  dy (- (cadr near_p) (cadr port_pt))
                  d_par (+ (* dx ux) (* dy uy))
                  d_perp (abs (+ (* (- dx) uy) (* dy ux))))
            (if (and (<= d_perp 25.0) (>= d_par -30.0) (<= d_par 65.0))
              (progn
                (setq score (+ (abs d_par) (* 2.0 d_perp) (if (and exp_w (> (abs (- e_w exp_w)) 5.0)) 50.0 0.0)))
                (if (< score best_score)
                  (setq best_score score best (list item far_p))
                )
              )
            )
          )
        )
      )
    )
  )
  (if best
    (progn
      (setq item (car best)
            cur_far (cadr best)
            chain_ents (list (nth 0 item))
            w_chain (nth 4 item)
            info_chain (nth 6 item)
            lay_chain (nth 7 item)
            typ_chain (nth 2 info_chain)
            keep_go T)
      ;; Tiếp tục gom các đoạn L3000/đoạn lẻ cùng tuyến, cùng kích thước nối thẳng sau nó
      (while keep_go
        (setq next_it nil best_d 1.0e9)
        (foreach item all_trays
          (setq e (nth 0 item) c0 (nth 1 item) c1 (nth 2 item) e_ang (nth 3 item) e_w (nth 4 item))
          (if (and (not (member e chain_ents))
                   (not (member e used_ents))
                   (or (not (numberp *t4_filter_elev*)) (_same_elev (_get_tray_elev e) *t4_filter_elev*))
                   (= (nth 2 (nth 6 item)) typ_chain)
                   (< (abs (- e_w w_chain)) 1.0))
            (progn
              (setq near_p nil far_p nil)
              (cond
                ((<= (abs (rtd (_norm_ang (- e_ang out_dir)))) 3.0)
                 (setq near_p c0 far_p c1))
                ((<= (abs (rtd (_norm_ang (- (+ e_ang pi) out_dir)))) 3.0)
                 (setq near_p c1 far_p c0))
              )
              (if near_p
                (progn
                  (setq d_gap (distance cur_far near_p))
                  (if (and (<= d_gap 25.0) (< d_gap best_d))
                    (setq best_d d_gap next_it (list item far_p))
                  )
                )
              )
            )
          )
        )
        (if next_it
          (setq chain_ents (cons (nth 0 (car next_it)) chain_ents)
                cur_far (cadr next_it))
          (setq keep_go nil)
        )
      )
      (list chain_ents cur_far w_chain info_chain lay_chain)
    )
    nil
  )
)

;; Gom cả tuyến máng thẳng về 2 phía tính từ 1 đoạn máng trên danh sách all_trays có sẵn
;; Trả về: (list all_ents p_start p_end e_ang e_w info lay)
(defun _trace_tray_both_ways_in (ent all_trays / ed bname info e_w e_len ep0 e_ang lay z c0 c1 ch_fwd ch_bwd ents p_s p_e *t4_filter_elev*)
  (if (and (_ent_alive ent) (setq bname (_get_eff_name ent)) (setq info (_parse_tray_full_info bname)))
    (progn
      (setq ed (entget ent) e_w (car info) e_len (cadr info)
            ep0 (cdr (assoc 10 ed)) e_ang (_ent_ang ed) lay (cdr (assoc 8 ed))
            z (if (>= (length ep0) 3) (caddr ep0) 0.0)
            *t4_filter_elev* (_get_tray_elev ent)
            c0 (_pt_z (polar ep0 (+ e_ang (/ pi 2.0)) (/ e_w 2.0)) z)
            c1 (_pt_z (polar c0 e_ang e_len) z)
            ch_fwd (_trace_tray_chain c1 e_ang e_w all_trays (list ent))
            ch_bwd (_trace_tray_chain c0 (_norm_ang (+ e_ang pi)) e_w all_trays (append (list ent) (if ch_fwd (car ch_fwd) nil)))
            ents (append (if ch_bwd (car ch_bwd) nil) (list ent) (if ch_fwd (car ch_fwd) nil))
            p_s (if ch_bwd (cadr ch_bwd) c0)
            p_e (if ch_fwd (cadr ch_fwd) c1))
      (list ents p_s p_e e_ang e_w info lay)
    )
    nil
  )
)

(defun _trace_tray_both_ways (ent)
  (_trace_tray_both_ways_in ent (_collect_all_trays))
)

;; Cập nhật kích thước dự kiến (new_w1, new_w2) cho 1 phụ kiện trong kế hoạch đổi kích thước
(defun _merge_fitting_plan (plan f_ent f_pt f_rot f_info role new_w / old_rec ftype cur_w1 cur_w2 upd_w1 upd_w2 new_rec)
  (setq ftype   (nth 0 f_info)
        old_rec (assoc f_ent plan)
        cur_w1  (if old_rec (nth 4 old_rec) (nth 1 f_info))
        cur_w2  (if old_rec (nth 5 old_rec) (nth 2 f_info)))
  (if (member ftype '("tee" "cross" "reducer"))
    (if (= role "W1")
      (setq upd_w1 new_w  upd_w2 cur_w2)
      (setq upd_w1 cur_w1 upd_w2 new_w)
    )
    (setq upd_w1 new_w upd_w2 new_w)
  )
  (setq new_rec (list f_ent f_pt f_rot f_info upd_w1 upd_w2))
  (if old_rec
    (subst new_rec old_rec plan)
    (cons new_rec plan)
  )
)

;; Lập kế hoạch đổi kích thước: gồm các tuyến máng + các phụ kiện liên kết cần điều chỉnh cho khớp
(defun _build_tray_resize_plan (start_run new_w cascade_flag all_trays all_fittings
                                / queue visited_ents tray_runs fit_plan cur_run p_s p_e e_ang e_w info
                                  end_pair hit f_ent f_pt f_rot f_info p_idx role ports idx p ch_next next_run e)
  (setq queue        (list start_run)
        visited_ents (nth 0 start_run)
        tray_runs    (list start_run)
        fit_plan     (list))
  (while queue
    (setq cur_run (car queue)
          queue   (cdr queue)
          p_s     (nth 1 cur_run)
          p_e     (nth 2 cur_run)
          e_ang   (nth 3 cur_run)
          e_w     (nth 4 cur_run)
          info    (nth 5 cur_run))
    (foreach end_pair (list (list p_s e_ang) (list p_e (_norm_ang (+ e_ang pi))))
      (setq hit (_find_fitting_at_tray_end (car end_pair) (cadr end_pair) (nth 2 info) e_w all_fittings))
      (if hit
        (progn
          (setq f_ent  (nth 0 hit)
                f_pt   (nth 1 hit)
                f_rot  (nth 2 hit)
                f_info (nth 3 hit)
                p_idx  (nth 5 hit)
                role   (nth 6 hit)
                fit_plan (_merge_fitting_plan fit_plan f_ent f_pt f_rot f_info role new_w))
          ;; Nếu chọn All: lan truyền tiếp qua các cổng cùng vai trò (cút 90/45, trục chính Tee/Cross)
          (if cascade_flag
            (progn
              (setq ports (_get_fitting_ports f_pt f_rot (nth 0 f_info) (nth 1 f_info) (nth 2 f_info))
                    idx   0)
              (while (< idx (length ports))
                (setq p (nth idx ports))
                (if (and (/= idx p_idx) (= (nth 3 p) role))
                  (progn
                    (setq ch_next (_trace_tray_chain (nth 0 p) (nth 1 p) (nth 4 p) all_trays visited_ents))
                    (if (and ch_next (< (abs (- (nth 2 ch_next) (nth 4 p))) 5.0))
                      (progn
                        (setq next_run (_trace_tray_both_ways_in (car (nth 0 ch_next)) all_trays))
                        (if (and next_run (not (member (car (nth 0 next_run)) visited_ents)))
                          (progn
                            (foreach e (nth 0 next_run) (setq visited_ents (cons e visited_ents)))
                            (setq tray_runs (cons next_run tray_runs)
                                  queue     (append queue (list next_run)))
                          )
                        )
                      )
                    )
                  )
                )
                (setq idx (1+ idx))
              )
            )
          )
        )
      )
    )
  )
  (list tray_runs fit_plan)
)

;; Tìm lại 1 đoạn máng còn sống quanh tâm tuyến vừa vẽ lại (để giữ chọn trong vòng lặp T4E)
(defun _find_live_tray_near (pt ref_ang / all_t best best_d it e c0 e_ang e_len dx dy proj perp)
  (setq all_t (_collect_all_trays) best nil best_d 1.0e9)
  (foreach it all_t
    (setq e (nth 0 it) c0 (nth 1 it) e_ang (nth 3 it) e_len (nth 5 it))
    (if (or (<= (abs (rtd (_norm_ang (- e_ang ref_ang)))) 5.0)
            (<= (abs (rtd (_norm_ang (- (+ e_ang pi) ref_ang)))) 5.0))
      (progn
        (setq dx   (- (car pt) (car c0))
              dy   (- (cadr pt) (cadr c0))
              proj (+ (* dx (cos e_ang)) (* dy (sin e_ang)))
              perp (abs (+ (* (- dx) (sin e_ang)) (* dy (cos e_ang)))))
        (if (and (>= proj -50.0) (<= proj (+ e_len 50.0)) (<= perp 50.0) (< perp best_d))
          (setq best_d perp best e)
        )
      )
    )
  )
  best
)

;; Hàm lõi cập nhật phụ kiện + tự động co giãn / đổi kích thước các tuyến máng nối vào
(defun _update_fitting_and_trays (ent p_new rot_new new_w1 new_w2 sync_trays update_trays_w
                                  / ed bname finfo ftype w1 w2 f_pref src_blk p_old rot_old lay_old base_z f_elev f_elev2 *t4_cur_elev* *t4_filter_elev*
                                    all_trays old_ports new_ports used_ents port_chains idx op ch
                                    new_btr new_ent dx dy pc np out_dir ux uy nx ny d_perp
                                    chain_ents p_far w_chain c_info c_lay port_new p_far_new rem_len target_w e warn_cnt)
  (setq *stage* "_update_fitting_and_trays")
  (if (and (_ent_alive ent) (setq bname (_get_eff_name ent)) (setq finfo (_parse_fitting_info bname)))
    (progn
      (setq ed (entget ent)
            ftype (nth 0 finfo) w1 (nth 1 finfo) w2 (nth 2 finfo)
            f_pref (nth 4 finfo) src_blk (nth 5 finfo)
            p_old (cdr (assoc 10 ed))
            base_z (if (>= (length p_old) 3) (caddr p_old) 0.0)
            p_old (_pt_z p_old base_z)
            p_new (_pt_z p_new base_z)
            rot_old (_ent_ang ed)
            rot_new (_norm_ang rot_new)
            lay_old (cdr (assoc 8 ed))
            f_elev (_get_tray_elev ent)
            f_elev2 (_get_tray_elev2 ent)
            *t4_cur_elev* f_elev
            *t4_filter_elev* f_elev
            warn_cnt 0)
      (_ensure_layer_ready lay_old)

      ;; 1) Chụp lại các tuyến máng nối vào từng cổng TRƯỚC khi thay đổi phụ kiện
      (if sync_trays
        (progn
          (setq all_trays (_collect_all_trays)
                old_ports (_get_fitting_ports p_old rot_old ftype w1 w2)
                new_ports (_get_fitting_ports p_new rot_new ftype new_w1 new_w2)
                used_ents (list) port_chains (list) idx 0)
          (while (< idx (length old_ports))
            (setq op (nth idx old_ports)
                  ch (_trace_tray_chain (nth 0 op) (nth 1 op) (nth 4 op) all_trays used_ents))
            (if ch (setq used_ents (append (car ch) used_ents)))
            (setq port_chains (cons (list idx op ch) port_chains)
                  idx (1+ idx))
          )
        )
      )

      ;; 2) Chèn phụ kiện mới trước (chỉ xoá phụ kiện cũ nếu tạo mới thành công)
      (setq new_btr (_make_btrname src_blk new_w1 new_w2)
            new_ent (_insert_fitting_on_layer_z p_new src_blk new_btr rot_new new_w1 new_w2 lay_old f_elev f_elev2))
      (if new_ent
        (progn
          (if (_ent_alive ent) (entdel ent))
          ;; 3) Co giãn / dịch song song / cập nhật bề rộng các tuyến máng nối vào
          (if sync_trays
            (progn
              (setq dx (- (car p_new) (car p_old))
                    dy (- (cadr p_new) (cadr p_old)))
              (foreach pc port_chains
                (setq idx (nth 0 pc) op (nth 1 pc) ch (nth 2 pc))
                (if ch
                  (progn
                    (setq chain_ents (nth 0 ch)
                          p_far      (nth 1 ch)
                          w_chain    (nth 2 ch)
                          c_info     (nth 3 ch)
                          c_lay      (nth 4 ch)
                          np         (nth idx new_ports)
                          port_new   (nth 0 np)
                          out_dir    (nth 1 op)
                          ux (cos out_dir) uy (sin out_dir)
                          nx (- uy) ny ux
                          d_perp (+ (* dx nx) (* dy ny))
                          p_far_new (if (> (abs d_perp) 1.0)
                                      (_pt_z (list (+ (car p_far) (* d_perp nx)) (+ (cadr p_far) (* d_perp ny))) (caddr p_far))
                                      p_far)
                          rem_len (+ (* (- (car p_far_new) (car port_new)) ux)
                                     (* (- (cadr p_far_new) (cadr port_new)) uy))
                          target_w (if update_trays_w (nth 4 np) w_chain))
                    (_ensure_layer_ready c_lay)
                    (cond
                      ((> rem_len 10.0)
                       (foreach e chain_ents (if (_ent_alive e) (entdel e)))
                       (_draw_run_on_layer port_new p_far_new target_w (atof *stdt_len*)
                                           (nth 2 c_info) (nth 3 c_info) (nth 4 c_info) (caddr p_far_new) c_lay)
                      )
                      ((>= rem_len -10.0)
                       (foreach e chain_ents (if (_ent_alive e) (entdel e)))
                      )
                      (t
                       (setq warn_cnt (1+ warn_cnt))
                      )
                    )
                  )
                )
              )
              (if (> warn_cnt 0)
                (princ (strcat "\nCanh bao: " (itoa warn_cnt) " nhanh mang qua ngan so voi khoang dich chuyen (da giu nguyen)."))
              )
            )
          )
          new_ent
        )
        (progn
          (princ "\nKhong the tao block phu kien moi (kiem tra thu muc block goc).")
          ent
        )
      )
    )
    nil
  )
)

;; Thực thi 1 thao tác chỉnh sửa phụ kiện: act = "Move" / "Size" / "Rotate" / "Flip"
(defun _edit_fitting_action (ent act old_polar / ed bname finfo ftype w1 w2 p_old rot_old p_new new_w1 new_w2 upd_kw upd_w d_deg rot_new p_flip res_ent)
  (setq ed (entget ent)
        bname (_get_eff_name ent)
        finfo (_parse_fitting_info bname)
        ftype (nth 0 finfo) w1 (nth 1 finfo) w2 (nth 2 finfo)
        p_old (cdr (assoc 10 ed))
        rot_old (_ent_ang ed)
        res_ent ent)
  (cond
    ;; 1. CHỈNH VỊ TRÍ PHỤ KIỆN
    ((= act "Move")
     (_apply_polar_snap rot_old *auto_snap* old_polar)
     (setq p_new (vl-catch-all-apply 'getpoint (list p_old "\nChon vi tri moi cho phu kien (hoac huong + nhap khoang cach): ")))
     (_apply_polar_snap nil nil old_polar)
     (if (and p_new (vl-consp p_new) (_valid_pt p_new) (> (distance (_xy p_old) (_xy p_new)) 0.5))
       (progn
         (setvar "OSMODE" 0)
         (setq res_ent (_update_fitting_and_trays ent p_new rot_old w1 w2 T nil))
       )
     )
    )

    ;; 2. THAY ĐỔI KÍCH THƯỚC PHỤ KIỆN
    ((= act "Size")
     (if (member ftype '("tee" "cross" "reducer"))
       (progn
         (setq new_w1 (getreal (strcat "\nNhap chieu rong chinh / dau vao W1 <" (rtos w1 2 0) ">: ")))
         (if (not (and new_w1 (numberp new_w1) (> new_w1 0.0))) (setq new_w1 w1))
         (setq new_w2 (getreal (strcat "\nNhap chieu rong nhanh / dau ra W2 <" (rtos w2 2 0) ">: ")))
         (if (not (and new_w2 (numberp new_w2) (> new_w2 0.0))) (setq new_w2 w2))
       )
       (progn
         (setq new_w1 (getreal (strcat "\nNhap chieu rong moi W <" (rtos w1 2 0) ">: ")))
         (if (not (and new_w1 (numberp new_w1) (> new_w1 0.0))) (setq new_w1 w1))
         (setq new_w2 new_w1)
       )
     )
     (if (or (/= (fix new_w1) (fix w1)) (/= (fix new_w2) (fix w2)))
       (progn
         (initget "Yes No")
         (setq upd_kw (getkword "\nCap nhat kich thuoc cac tuyen mang noi vao? [Yes/No] <Yes>: "))
         (setq upd_w (not (= upd_kw "No")))
         (setvar "OSMODE" 0)
         (setq res_ent (_update_fitting_and_trays ent p_old rot_old new_w1 new_w2 T upd_w))
       )
       (princ "\nKich thuoc khong thay doi.")
     )
    )

    ;; 3. XOAY PHỤ KIỆN
    ((= act "Rotate")
     (setq d_deg (getreal "\nNhap goc xoay (do, nguoc chieu kim dong ho) <90>: "))
     (if (not (numberp d_deg)) (setq d_deg 90.0))
     (setvar "OSMODE" 0)
     (setq rot_new (_norm_ang (+ rot_old (dtr d_deg))))
     (setq res_ent (_update_fitting_and_trays ent p_old rot_new w1 w2 nil nil))
    )

    ;; 4. LẬT HƯỚNG PHỤ KIỆN
    ((= act "Flip")
     (setvar "OSMODE" 0)
     (cond
       ((= ftype "reducer")
        ;; Đảo chiều côn giữ nguyên tâm đoạn côn
        (setq p_flip (_pt_z (polar p_old rot_old *reducer_len*) (if (>= (length p_old) 3) (caddr p_old) 0.0))
              rot_new (_norm_ang (+ rot_old pi)))
        (setq res_ent (_update_fitting_and_trays ent p_flip rot_new w1 w2 nil nil))
       )
       ((= ftype "elbow90")
        (setq rot_new (_norm_ang (- rot_old (/ pi 2.0))))
        (setq res_ent (_update_fitting_and_trays ent p_old rot_new w1 w2 nil nil))
       )
       ((= ftype "elbow45")
        (setq rot_new (_norm_ang (- rot_old (* 0.75 pi))))
        (setq res_ent (_update_fitting_and_trays ent p_old rot_new w1 w2 nil nil))
       )
       (t
        (setq rot_new (_norm_ang (+ rot_old pi)))
        (setq res_ent (_update_fitting_and_trays ent p_old rot_new w1 w2 nil nil))
       )
     )
    )
  )
  res_ent
)

;; Thực thi thao tác chỉnh sửa máng thẳng: act = "Size" / "Move"
;; Tự động nhận diện phụ kiện gắn ở 2 đầu máng để điều chỉnh phụ kiện cho khớp
(defun _edit_tray_action (ent act / tr ents p_s p_e e_ang e_w info lay scope new_w p_from p_to dx dy z e ed p0 new_ents t_elev *t4_cur_elev* *t4_filter_elev*
                                    start_run all_trays all_fittings hit_s hit_e h fit_names fit_cnt fit_mode mid_pt
                                    plan tray_runs fit_plan r fp f_ent f_pt f_rot f_info f_nw1 f_nw2 upd_f_cnt)
  (setq t_elev (_get_tray_elev ent)
        *t4_cur_elev* t_elev
        *t4_filter_elev* t_elev
        tr (_trace_tray_both_ways ent))
  (if tr
    (progn
      (setq ents (nth 0 tr) p_s (nth 1 tr) p_e (nth 2 tr)
            e_ang (nth 3 tr) e_w (nth 4 tr) info (nth 5 tr) lay (nth 6 tr))
      (_ensure_layer_ready lay)
      (cond
        ((= act "Size")
         (setq new_w (getreal (strcat "\nNhap chieu rong moi W cho mang <" (rtos e_w 2 0) ">: ")))
         (if (and new_w (numberp new_w) (> new_w 0.0) (/= (fix new_w) (fix e_w)))
           (progn
             (if (> (length ents) 1)
               (progn
                 (initget "All Single")
                 (setq scope (getkword (strcat "\nDoi ca tuyen thang (" (itoa (length ents)) " doan) hay chi 1 doan? [All/Single] <All>: ")))
               )
               (setq scope "All")
             )
             (if (= scope "Single")
               (progn
                 (setq ed (entget ent) p0 (cdr (assoc 10 ed))
                       z (if (>= (length p0) 3) (caddr p0) 0.0)
                       p_s (_pt_z (polar p0 (+ e_ang (/ pi 2.0)) (/ e_w 2.0)) z)
                       p_e (_pt_z (polar p_s e_ang (cadr info)) z)
                       start_run (list (list ent) p_s p_e e_ang e_w info lay))
               )
               (setq start_run (list ents p_s p_e e_ang e_w info lay))
             )

             ;; Quét nhận diện phụ kiện gắn ở 2 đầu máng
             (setq all_trays    (_collect_all_trays)
                   all_fittings (_collect_all_fittings)
                   hit_s (_find_fitting_at_tray_end (nth 1 start_run) (nth 3 start_run) (nth 2 info) e_w all_fittings)
                   hit_e (_find_fitting_at_tray_end (nth 2 start_run) (_norm_ang (+ (nth 3 start_run) pi)) (nth 2 info) e_w all_fittings)
                   fit_names ""
                   fit_cnt 0)
             (foreach h (list hit_s hit_e)
               (if h
                 (setq fit_cnt   (1+ fit_cnt)
                       fit_names (strcat fit_names (if (/= fit_names "") ", " "") (strcase (nth 0 (nth 3 h)))))
               )
             )

             (setq fit_mode "No")
             (if (> fit_cnt 0)
               (progn
                 (princ (strcat "\nTim thay " (itoa fit_cnt) " phu kien noi vao dau mang (" fit_names ")."))
                 (if (= scope "Single")
                   (progn
                     (initget "Yes No")
                     (setq fit_mode (getkword "\nDieu chinh phu kien cho khop? [Yes/No] <Yes>: "))
                   )
                   (progn
                     (princ "\n  Yes = Sua mang nay + phu kien 2 dau | All = Sua ca nhanh cung kho qua phu kien | No = Chi sua mang")
                     (initget "Yes All No")
                     (setq fit_mode (getkword "\nDieu chinh phu kien cho khop? [Yes/All/No] <Yes>: "))
                   )
                 )
                 (if (not fit_mode) (setq fit_mode "Yes"))
               )
             )

             (setvar "OSMODE" 0)
             (setq mid_pt (_pt_z (list (/ (+ (car (nth 1 start_run)) (car (nth 2 start_run))) 2.0)
                                       (/ (+ (cadr (nth 1 start_run)) (cadr (nth 2 start_run))) 2.0))
                                 (caddr (nth 1 start_run))))

             (if (= fit_mode "No")
               (progn
                 (foreach e (nth 0 start_run) (if (_ent_alive e) (entdel e)))
                 (setq new_ents (_draw_run_on_layer (nth 1 start_run) (nth 2 start_run) new_w (atof *stdt_len*)
                                                    (nth 2 info) (nth 3 info) (nth 4 info) (caddr (nth 1 start_run)) lay))
                 (if new_ents (car new_ents) nil)
               )
               (progn
                 (setq plan      (_build_tray_resize_plan start_run new_w (= fit_mode "All") all_trays all_fittings)
                       tray_runs (car plan)
                       fit_plan  (cadr plan)
                       upd_f_cnt 0)
                 ;; Bước 1: Cập nhật bề rộng các tuyến máng trong kế hoạch (giữ nguyên 2 đầu mút cũ để khớp cổng phụ kiện)
                 (foreach r tray_runs
                   (_ensure_layer_ready (nth 6 r))
                   (foreach e (nth 0 r) (if (_ent_alive e) (entdel e)))
                   (_draw_run_on_layer (nth 1 r) (nth 2 r) new_w (atof *stdt_len*)
                                       (nth 2 (nth 5 r)) (nth 3 (nth 5 r)) (nth 4 (nth 5 r)) (caddr (nth 1 r)) (nth 6 r))
                 )
                 ;; Bước 2: Cập nhật phụ kiện + tự co giãn lại mép các tuyến máng nối vào từng cổng
                 (foreach fp fit_plan
                   (setq f_ent  (nth 0 fp)
                         f_pt   (nth 1 fp)
                         f_rot  (nth 2 fp)
                         f_info (nth 3 fp)
                         f_nw1  (nth 4 fp)
                         f_nw2  (nth 5 fp))
                   (if (and (_ent_alive f_ent)
                            (or (/= (fix f_nw1) (fix (nth 1 f_info)))
                                (/= (fix f_nw2) (fix (nth 2 f_info)))))
                     (progn
                       (_update_fitting_and_trays f_ent f_pt f_rot f_nw1 f_nw2 T nil)
                       (setq upd_f_cnt (1+ upd_f_cnt))
                     )
                   )
                 )
                 (princ (strcat "\nDa cap nhat " (itoa (length tray_runs)) " tuyen mang va " (itoa upd_f_cnt) " phu kien."))
                 (_find_live_tray_near mid_pt e_ang)
               )
             )
           )
           ent
         )
        )
        ((= act "Move")
         (setq p_from (vl-catch-all-apply 'getpoint (list "\nChon diem goc de dich chuyen tuyen mang: ")))
         (if (and p_from (vl-consp p_from) (_valid_pt p_from))
           (progn
             (setq p_to (vl-catch-all-apply 'getpoint (list p_from "\nChon diem dich moi: ")))
             (if (and p_to (vl-consp p_to) (_valid_pt p_to))
               (progn
                 (setq dx (- (car p_to) (car p_from))
                       dy (- (cadr p_to) (cadr p_from)))
                 (foreach e ents
                   (if (_ent_alive e)
                     (progn
                       (setq ed (entget e) p0 (cdr (assoc 10 ed)))
                       (entmod (subst (cons 10 (list (+ (car p0) dx) (+ (cadr p0) dy) (if (>= (length p0) 3) (caddr p0) 0.0)))
                                      (assoc 10 ed) ed))
                     )
                   )
                 )
               )
             )
           )
         )
         ent
       )
      )
    )
    ent
  )
)

;; Hàm điều khiển chung cho T4E / T4M / T4S
(defun _t4_edit_core (quick_mode / *error* acapp acdoc old_cmd old_os old_att old_polar undo_mark hi_ent sel ent bname finfo tinfo edit_loop kw label)
  (setq acapp (vlax-get-acad-object) acdoc (vla-get-ActiveDocument acapp)
        old_cmd (getvar "CMDECHO") old_os (getvar "OSMODE") old_att (getvar "ATTREQ")
        old_polar (list (getvar "AUTOSNAP") (getvar "POLARANG") (getvar "POLARMODE") (getvar "POLARADDANG") (getvar "ORTHOMODE"))
        hi_ent nil undo_mark nil)
  (setvar "CMDECHO" 0) (setvar "ATTREQ" 0)

  (defun *error* (msg)
    (if (and hi_ent (_ent_alive hi_ent)) (redraw hi_ent 4))
    (_apply_polar_snap nil nil old_polar)
    (if undo_mark (progn (vl-catch-all-apply 'vla-EndUndoMark (list acdoc)) (setq undo_mark nil)))
    (setq *t4_filter_elev* nil)
    (setvar "CMDECHO" old_cmd) (setvar "OSMODE" old_os) (setvar "ATTREQ" old_att)
    (if (and msg (= (type msg) 'STR) (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\nError: " msg " [stage: " (vl-princ-to-string *stage*) "]"))
    )
    (princ)
  )

  ;; Kiểm tra & bỏ đóng băng/mở khóa Layer 0 và mở khóa Layer hiện hành
  (_prepare_layers)

  (setq sel (vl-catch-all-apply 'entsel
              (list (cond
                      ((= quick_mode "Move") "\nChon phu kien hoac mang can CHINH VI TRI: ")
                      ((= quick_mode "Size") "\nChon phu kien hoac mang can DOI KICH THUOC: ")
                      (t "\nChon phu kien hoac mang can chinh sua: ")
                    ))))
  (if (and sel (vl-consp sel) (setq ent (car sel)) (= (cdr (assoc 0 (entget ent))) "INSERT"))
    (progn
      (_ensure_layer_ready (cdr (assoc 8 (entget ent))))
      (setq bname (_get_eff_name ent)
            finfo (_parse_fitting_info bname)
            tinfo (if (not finfo) (_parse_tray_full_info bname) nil))
      (cond
        ;; ĐỐI TƯỢNG LÀ PHỤ KIỆN
        (finfo
         (setq edit_loop T)
         (while (and edit_loop (_ent_alive ent) (setq finfo (_parse_fitting_info (_get_eff_name ent)))) ;; [FIX 11]
           (setq finfo (_parse_fitting_info (_get_eff_name ent))
                 label (strcat (strcase (nth 3 finfo)) " " (strcase (nth 0 finfo)) " "
                               (rtos (nth 1 finfo) 2 0)
                               (if (member (nth 0 finfo) '("tee" "cross" "reducer"))
                                 (strcat "x" (rtos (nth 2 finfo) 2 0)) "")))
           (setq hi_ent ent) (redraw hi_ent 3)
           (if quick_mode
             (setq kw quick_mode edit_loop nil)
             (progn
               (princ (strcat "\nDang chon: " label))
               (initget "Move Size Rotate Flip")
               (setq kw (getkword "\nChon thao tac [Move/Size/Rotate/Flip] <Exit>: "))
             )
           )
           (if (and hi_ent (_ent_alive hi_ent)) (redraw hi_ent 4))
           (setq hi_ent nil)
           (if kw
             (progn
               (vla-StartUndoMark acdoc) (setq undo_mark T)
               (setvar "OSMODE" old_os)
               (setq ent (_edit_fitting_action ent kw old_polar))
               (setvar "OSMODE" old_os)
               (vla-EndUndoMark acdoc) (setq undo_mark nil)
             )
             (setq edit_loop nil)
           )
         )
        )

        ;; ĐỐI TƯỢNG LÀ MÁNG THẲNG
        (tinfo
         (setq edit_loop T)
         (while (and edit_loop (_ent_alive ent) (setq tinfo (_parse_tray_full_info (_get_eff_name ent)))) ;; [FIX 11]
           (setq tinfo (_parse_tray_full_info (_get_eff_name ent))
                 label (strcat (nth 2 tinfo) " W" (rtos (car tinfo) 2 0)))
           (setq hi_ent ent) (redraw hi_ent 3)
           (if quick_mode
             (setq kw quick_mode edit_loop nil)
             (progn
               (princ (strcat "\nDang chon: " label))
               (initget "Size Move")
               (setq kw (getkword "\nChon thao tac [Size/Move] <Exit>: "))
             )
           )
           (if (and hi_ent (_ent_alive hi_ent)) (redraw hi_ent 4))
           (setq hi_ent nil)
           (if kw
             (progn
               (vla-StartUndoMark acdoc) (setq undo_mark T)
               (setvar "OSMODE" old_os)
               (setq ent (_edit_tray_action ent kw))
               (setvar "OSMODE" old_os)
               (vla-EndUndoMark acdoc) (setq undo_mark nil)
             )
             (setq edit_loop nil)
           )
         )
        )

        (t (princ (strcat "\nBlock \"" bname "\" khong phai phu kien hay mang cua T4.")))
      )
    )
    (princ "\nChua chon dung doi tuong block.")
  )
  (*error* nil)
)

;; Lệnh chỉnh sửa tổng hợp (Move / Size / Rotate / Flip)
(defun c:t4e () (_t4_edit_core nil))
;; Lệnh tắt chỉnh vị trí nhanh
(defun c:t4m () (_t4_edit_core "Move"))
;; Lệnh tắt đổi kích thước nhanh
(defun c:t4s () (_t4_edit_core "Size"))

;; =========================================================================
;; PHẦN 8: XEM / SỬA XDATA (T4X / T4Z) & THỐNG KÊ KHỐI LƯỢNG (T4TK)
;; =========================================================================

;; Hàm hỗ trợ cập nhật / ghi đè XDATA cho 1 block
;; overwrite_flag = T: đọc lại thông tin chuẩn từ tên block để ghi đè hoàn toàn XDATA (dùng cho máng cũ)
;; new_elev2 = nil: giữ nguyên độ chênh cũ (hoặc bằng new_elev nếu ghi đè)
(defun _apply_t4z_to_ent (ent new_elev new_elev2 overwrite_flag / xd bname tinfo finfo e2)
  (if (and ent (_ent_alive ent) (numberp new_elev))
    (progn
      (setq xd (_get_tray_xdata ent)
            bname (_get_eff_name ent))
      (cond
        ((and (not overwrite_flag) xd (/= (nth 2 xd) ""))
         (setq e2 (if (numberp new_elev2)
                    (float new_elev2)
                    (+ (float new_elev) (- (float (nth 1 xd)) (float (nth 0 xd))))))
         (_set_tray_xdata ent new_elev e2 (nth 2 xd) (nth 3 xd) (nth 4 xd) (nth 5 xd))
         T
        )
        ((setq tinfo (_parse_tray_full_info bname))
         (_set_tray_xdata ent new_elev new_elev (nth 2 tinfo) "STRAIGHT" (nth 0 tinfo) (nth 1 tinfo))
         T
        )
        ((setq finfo (_parse_fitting_info bname))
         (setq e2 (if (and (numberp new_elev2) (member (strcase (nth 0 finfo)) '("ELBOWUP" "ELBOWDOWN")))
                    (float new_elev2)
                    (float new_elev)))
         (_set_tray_xdata ent new_elev e2 (strcase (nth 3 finfo)) (strcase (nth 0 finfo)) (nth 1 finfo) (nth 2 finfo))
         T
        )
        (t nil)
      )
    )
    nil
  )
)

;; Lệnh T4X: Xem thông tin XDATA của block máng điện / phụ kiện bằng hộp thoại DCL
(defun c:t4x ( / loop sel ent bname lay xd tinfo finfo elev elev2 syst kind w1 v2 has_xd dim_str z_str z2_str st_str
                 dcl_file fp dcl_id res)
  (setq loop T)
  (while loop
    (setq sel (vl-catch-all-apply 'entsel (list "\nChon block mang/phu kien de xem XDATA <Thoat>: ")))
    (cond
      ((or (vl-catch-all-error-p sel) (null sel))
       (setq loop nil)
      )
      ((and (vl-consp sel) (setq ent (car sel)) (= (cdr (assoc 0 (entget ent))) "INSERT"))
       (setq bname  (_get_eff_name ent)
             lay    (cdr (assoc 8 (entget ent)))
             xd     (_get_tray_xdata ent)
             has_xd (if xd T nil)
             tinfo  (_parse_tray_full_info bname)
             finfo  (if (not tinfo) (_parse_fitting_info bname) nil)
             elev   (_get_tray_elev ent)
             elev2  (_get_tray_elev2 ent))
       (cond
         (has_xd (setq syst (nth 2 xd) kind (nth 3 xd) w1 (nth 4 xd) v2 (nth 5 xd)))
         (tinfo  (setq syst (nth 2 tinfo) kind "STRAIGHT" w1 (nth 0 tinfo) v2 (nth 1 tinfo)))
         (finfo  (setq syst (strcase (nth 3 finfo)) kind (strcase (nth 0 finfo)) w1 (nth 1 finfo) v2 (nth 2 finfo)))
         (t      (setq syst "N/A" kind "N/A" w1 0.0 v2 0.0))
       )
       (setq dim_str (cond
                       ((= (strcase kind) "STRAIGHT") (strcat "W" (rtos w1 2 0) " x L" (rtos v2 2 0) " mm"))
                       ((and (> v2 0.0) (/= (fix w1) (fix v2))) (strcat "W" (rtos w1 2 0) " x W" (rtos v2 2 0) " mm"))
                       ((> w1 0.0) (strcat "W" (rtos w1 2 0) " mm"))
                       (t "N/A")
                     )
             z_str   (strcat (if (>= elev 0.0) "+" "") (rtos elev 2 0) " mm")
             z2_str  (if (not (_same_elev elev elev2))
                       (strcat (if (>= elev2 0.0) "+" "") (rtos elev2 2 0) " mm (dH = " (rtos (abs (- elev2 elev)) 2 0) " mm)")
                       "Khong doi cao do")
             st_str  (if has_xd "Da gan XDATA (T4_TRAY)" "Chua co XDATA (doc theo Z diem chen)"))

       (setq dcl_file (vl-filename-mktemp "t4x.dcl")
             fp (open dcl_file "w"))
       (write-line "t4xDlg : dialog { label = \"Thong tin XDATA - Mang dien T4\"; : boxed_column { label = \"Chi tiet doi tuong\"; : row { : text { label = \"Block:\"; width = 14; } : text { key = \"v_blk\"; width = 34; } } : row { : text { label = \"Layer:\"; width = 14; } : text { key = \"v_lay\"; width = 34; } } : row { : text { label = \"He thong:\"; width = 14; } : text { key = \"v_sys\"; width = 34; } } : row { : text { label = \"Hang muc:\"; width = 14; } : text { key = \"v_knd\"; width = 34; } } : row { : text { label = \"Kich thuoc:\"; width = 14; } : text { key = \"v_dim\"; width = 34; } } : row { : text { label = \"Cao do (Z):\"; width = 14; } : text { key = \"v_z\"; width = 34; } } : row { : text { label = \"Cao do dich:\"; width = 14; } : text { key = \"v_z2\"; width = 34; } } : row { : text { label = \"Trang thai:\"; width = 14; } : text { key = \"v_st\"; width = 34; } } } : row { : button { label = \"Chon tiep\"; key = \"pick\"; is_default = true; } : button { label = \"Dong\"; key = \"close\"; is_cancel = true; } } }" fp)
       (close fp)
       (setq dcl_id (load_dialog dcl_file))
       (if (new_dialog "t4xDlg" dcl_id)
         (progn
           (set_tile "v_blk" bname)
           (set_tile "v_lay" lay)
           (set_tile "v_sys" syst)
           (set_tile "v_knd" (_t4_kind_label (strcase kind)))
           (set_tile "v_dim" dim_str)
           (set_tile "v_z"   z_str)
           (set_tile "v_z2"  z2_str)
           (set_tile "v_st"  st_str)
           (action_tile "pick"  "(done_dialog 2)")
           (action_tile "close" "(done_dialog 0)")
           (setq res (start_dialog))
           (if (/= res 2) (setq loop nil))
         )
         (setq loop nil)
       )
       (if dcl_id (unload_dialog dcl_id))
       (vl-file-delete dcl_file)
      )
      (t
       (princ "\nDoi tuong vua chon khong phai Block (INSERT).")
      )
    )
  )
  (princ)
)

;; Lệnh T4Z: Hộp thoại DCL sửa hoặc ghi đè XDATA cao độ lên 1 hoặc nhiều block máng/phụ kiện cũ
(defun c:t4z ( / ss i e cnt t4_ents bname cur_z cur_z2 dcl_file fp dcl_id res z_in z2_in ovw_in new_z new_z2)
  (princ "\nChon cac block mang / phu kien can sua hoac ghi de XDATA: ")
  (if (setq ss (ssget '((0 . "INSERT"))))
    (progn
      (setq i 0 t4_ents (list))
      (while (< i (sslength ss))
        (setq e (ssname ss i) i (1+ i) bname (_get_eff_name e))
        (if (or (_parse_tray_full_info bname) (_parse_fitting_info bname))
          (setq t4_ents (cons e t4_ents))
        )
      )
      (if (null t4_ents)
        (princ "\nKhong co block mang dien hoac phu kien T4 nao trong vung chon.")
        (progn
          (setq t4_ents (reverse t4_ents)
                cur_z   (_get_tray_elev (car t4_ents))
                cur_z2  (_get_tray_elev2 (car t4_ents))
                dcl_file (vl-filename-mktemp "t4z.dcl")
                fp (open dcl_file "w"))
          (write-line "t4zDlg : dialog { label = \"Sua / Ghi de XDATA Cao do (T4Z)\"; : text { key = \"info\"; } : boxed_column { label = \"Thong so cao do (mm)\"; : edit_box { label = \"Cao do Z (mm):\"; key = \"z_val\"; edit_width = 14; } : edit_box { label = \"Cao do dich Z2 (Up/Down, bo trong = giu):\"; key = \"z2_val\"; edit_width = 14; } : toggle { label = \"Ghi de toan bo XDATA tu ten block (dung cho mang cu)\"; key = \"ovw\"; } } : errtile { key = \"error\"; } ok_cancel; }" fp)
          (close fp)
          (setq dcl_id (load_dialog dcl_file))
          (if (new_dialog "t4zDlg" dcl_id)
            (progn
              (set_tile "info" (strcat "Da chon: " (itoa (length t4_ents)) " doi tuong T4 | Cao do hien tai: " (rtos cur_z 2 0) " mm"))
              (set_tile "z_val" (rtos cur_z 2 0))
              (set_tile "z2_val" (if (not (_same_elev cur_z cur_z2)) (rtos cur_z2 2 0) ""))
              (set_tile "ovw" "1")
              (action_tile "accept"
                (strcat
                  "(if (and (numberp (distof (get_tile \"z_val\") 2)) "
                  "(or (= (vl-string-trim \" \" (get_tile \"z2_val\")) \"\") (numberp (distof (get_tile \"z2_val\") 2)))) "
                  "(progn (setq z_in (get_tile \"z_val\") z2_in (vl-string-trim \" \" (get_tile \"z2_val\")) ovw_in (= (get_tile \"ovw\") \"1\")) (done_dialog 1)) "
                  "(set_tile \"error\" \"Cao do Z va Z2 phai la so hop le (mm)\"))"))
              (setq res (start_dialog))
              (if (= res 1)
                (progn
                  (setq new_z  (float (atof z_in))
                        new_z2 (if (/= z2_in "") (float (atof z2_in)) nil)
                        cnt    0)
                  (foreach e t4_ents
                    (if (_apply_t4z_to_ent e new_z new_z2 ovw_in)
                      (setq cnt (1+ cnt))
                    )
                  )
                  (princ (strcat "\nDa " (if ovw_in "ghi de" "cap nhat") " XDATA (Z = " (rtos new_z 2 0) " mm) cho " (itoa cnt) " doi tuong T4."))
                )
              )
            )
          )
          (if dcl_id (unload_dialog dcl_id))
          (vl-file-delete dcl_file)
        )
      )
    )
    (princ "\nKhong chon duoc doi tuong nao.")
  )
  (princ)
)

;; Hàm đệm chuỗi bên phải cho bảng in Command Line
(defun _t4_pad (s width / len out)
  (setq out (if (= (type s) 'STR) s (vl-princ-to-string s))
        len (strlen out))
  (while (< len width)
    (setq out (strcat out " ") len (1+ len))
  )
  out
)

;; Hàm cộng dồn vào bảng assoc: key -> (list val_len val_cnt)
(defun _t4_acc_bom (tbl key add_len add_cnt / rec)
  (if (setq rec (assoc key tbl))
    (subst (list key (+ (nth 1 rec) add_len) (+ (nth 2 rec) add_cnt)) rec tbl)
    (cons (list key add_len add_cnt) tbl)
  )
)

;; Định dạng tên hạng mục phụ kiện tiếng Việt không dấu gọn gàng
(defun _t4_kind_label (kind)
  (cond
    ((= kind "STRAIGHT")  "Mang thang")
    ((= kind "RISER")     "Mang dung (Len/Xuong)")
    ((= kind "ELBOW90")   "Cut 90 do")
    ((= kind "ELBOW45")   "Cut 45 do")
    ((= kind "TEE")       "Te (Tee)")
    ((= kind "CROSS")     "Chu thap (Cross)")
    ((= kind "REDUCER")   "Con thu (Reducer)")
    ((= kind "ELBOWUP")   "Cut len (Up)")
    ((= kind "ELBOWDOWN") "Cut xuong (Down)")
    (t kind)
  )
)

;; Chèn bảng ACAD_TABLE vào bản vẽ
(defun _t4_insert_bom_table (pt rows by_z / doc sp th row_h tbl r idx row col_ws c)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
        sp  (if (= (getvar "TILEMODE") 1) (vla-get-ModelSpace doc) (vla-get-PaperSpace doc))
        th  (max 150.0 (if (> (getvar "TEXTSIZE") 10.0) (getvar "TEXTSIZE") 200.0))
        row_h (* th 2.4))
  (setq tbl (vl-catch-all-apply 'vla-AddTable
              (list sp (vlax-3d-point (_pt_z pt 0.0)) (+ (length rows) 2) (if by_z 7 6) row_h (* th 12.0))))
  (if (not (vl-catch-all-error-p tbl))
    (progn
      (vl-catch-all-apply 'vla-put-RegenerateTableSuppressed (list tbl :vlax-true))
      ;; Đặt chiều rộng cột
      (setq col_ws (if by_z
                     (list (* th 4.0) (* th 9.0) (* th 16.0) (* th 11.0) (* th 9.0) (* th 7.0) (* th 10.0))
                     (list (* th 4.0) (* th 9.0) (* th 16.0) (* th 12.0) (* th 7.0) (* th 10.0)))
            c 0)
      (foreach w col_ws
        (vl-catch-all-apply 'vla-SetColumnWidth (list tbl c w))
        (setq c (1+ c))
      )
      ;; Tiêu đề bảng
      (vl-catch-all-apply 'vla-SetText (list tbl 0 0 "BANG THONG KE KHOI LUONG MANG DIEN"))
      (vl-catch-all-apply 'vla-SetTextHeight (list tbl 1 (* th 1.3)))
      (vl-catch-all-apply 'vla-SetTextHeight (list tbl 2 th))
      (vl-catch-all-apply 'vla-SetTextHeight (list tbl 4 th))
      ;; Header cột
      (setq idx 0)
      (foreach hdr (if by_z
                     '("STT" "He thong" "Hang muc" "Kich thuoc" "Cao do Z" "Don vi" "Khoi luong")
                     '("STT" "He thong" "Hang muc" "Kich thuoc" "Don vi" "Khoi luong"))
        (vl-catch-all-apply 'vla-SetText (list tbl 1 idx hdr))
        (setq idx (1+ idx))
      )
      ;; Dữ liệu
      (setq r 2)
      (foreach row rows
        (setq idx 0)
        (foreach val row
          (vl-catch-all-apply 'vla-SetText (list tbl r idx val))
          (setq idx (1+ idx))
        )
        (setq r (1+ r))
      )
      (vl-catch-all-apply 'vla-put-RegenerateTableSuppressed (list tbl :vlax-false))
      T
    )
    nil
  )
)

;; Xuất file CSV mở trực tiếp bằng Excel
(defun _t4_export_bom_csv (rows by_z / fname fp row line)
  (setq fname (getfiled "Luu file thong ke khoi luong (CSV)" "ThongKe_MangDien.csv" "csv" 1))
  (if fname
    (if (setq fp (open fname "w"))
      (progn
        (write-line (if by_z
                      "STT,He thong,Hang muc,Kich thuoc,Cao do Z (mm),Don vi,Khoi luong"
                      "STT,He thong,Hang muc,Kich thuoc,Don vi,Khoi luong")
                    fp)
        (foreach row rows
          (setq line "")
          (foreach val row
            (setq line (strcat line (if (= line "") "" ",") "\"" val "\""))
          )
          (write-line line fp)
        )
        (close fp)
        (princ (strcat "\nDa xuat file CSV thanh cong: " fname))
        T
      )
      (progn (princ "\nKhong the mo file de ghi (kiem tra file dang mo trong Excel).") nil)
    )
  )
)

;; Lệnh T4TK: Thống kê khối lượng máng điện & phụ kiện (có hỗ trợ cao độ XDATA & máng đứng Riser)
(defun c:t4tk ( / ss i e bname tinfo finfo elev elev2 dh by_z_kw by_z
                  bom_straight bom_riser bom_fit key rec sorted_s sorted_r sorted_f
                  rows stt syst kind dim_str z_str qty_str out_kw pt_tbl)
  (princ "\nChon vung mang dien can thong ke (Enter de chon TOAN BO ban ve): ")
  (setq ss (ssget '((0 . "INSERT"))))
  (if (not ss)
    (setq ss (ssget "_X" (list '(0 . "INSERT") (cons 410 (getvar "CTAB")))))
  )
  (if (and ss (> (sslength ss) 0))
    (progn
      (initget "Gop TheoZ")
      (setq by_z_kw (getkword "\nThong ke gop chung hay tach theo cao do XDATA? [Gop/TheoZ] <Gop>: ")
            by_z    (= by_z_kw "TheoZ")
            bom_straight (list)
            bom_riser    (list)
            bom_fit      (list)
            i 0)
      (while (< i (sslength ss))
        (setq e (ssname ss i) i (1+ i))
        (if (_ent_alive e)
          (progn
            (setq bname (_get_eff_name e)
                  elev  (_get_tray_elev e)
                  elev2 (_get_tray_elev2 e))
            (cond
              ((setq tinfo (_parse_tray_full_info bname))
               ;; (list w_val l_val typ t_pref src_blk)
               (setq key (list (strcase (nth 2 tinfo))
                               "STRAIGHT"
                               (rtos (nth 0 tinfo) 2 0)
                               ""
                               (if by_z (rtos elev 2 0) "ALL")))
               (setq bom_straight (_t4_acc_bom bom_straight key (nth 1 tinfo) 1))
              )
              ((setq finfo (_parse_fitting_info bname))
               ;; (list ftype w1 w2 ttype f_pref src_blk)
               (setq syst (strcase (nth 3 finfo))
                     kind (strcase (nth 0 finfo))
                     key  (list syst
                                kind
                                (rtos (nth 1 finfo) 2 0)
                                (if (/= (fix (nth 1 finfo)) (fix (nth 2 finfo))) (rtos (nth 2 finfo) 2 0) "")
                                (if by_z (rtos elev 2 0) "ALL")))
               (setq bom_fit (_t4_acc_bom bom_fit key 0.0 1))
               ;; Nếu là cút lên/xuống có chênh cao độ -> cộng vào phần máng đứng (Riser)
               (if (and (member kind '("ELBOWUP" "ELBOWDOWN"))
                        (> (setq dh (abs (- elev2 elev))) 1.0))
                 (progn
                   (setq key (list syst "RISER" (rtos (nth 1 finfo) 2 0) "" (if by_z (strcat (rtos elev 2 0) "->" (rtos elev2 2 0)) "ALL")))
                   (setq bom_riser (_t4_acc_bom bom_riser key dh 1))
                 )
               )
              )
            )
          )
        )
      )

      (if (and (null bom_straight) (null bom_fit) (null bom_riser))
        (princ "\nKhong tim thay block mang dien hoac phu kien T4 nao trong vung chon.")
        (progn
          ;; Sắp xếp kết quả theo Hệ thống -> Hạng mục -> Bề rộng -> Cao độ
          (defun _t4_sort_bom (lst)
            (vl-sort lst
              (function (lambda (a b / ka kb)
                (setq ka (car a) kb (car b))
                (cond
                  ((/= (nth 0 ka) (nth 0 kb)) (< (nth 0 ka) (nth 0 kb)))
                  ((/= (nth 1 ka) (nth 1 kb)) (< (nth 1 ka) (nth 1 kb)))
                  ((/= (atof (nth 2 ka)) (atof (nth 2 kb))) (< (atof (nth 2 ka)) (atof (nth 2 kb))))
                  ((/= (atof (nth 3 ka)) (atof (nth 3 kb))) (< (atof (nth 3 ka)) (atof (nth 3 kb))))
                  (t (< (nth 4 ka) (nth 4 kb)))
                )
              ))
            )
          )
          (setq sorted_s (_t4_sort_bom bom_straight)
                sorted_r (_t4_sort_bom bom_riser)
                sorted_f (_t4_sort_bom bom_fit)
                rows (list)
                stt 1)

          ;; Xây dựng danh sách dòng hiển thị
          (foreach rec (append sorted_s sorted_r)
            (setq key     (car rec)
                  syst    (nth 0 key)
                  kind    (_t4_kind_label (nth 1 key))
                  dim_str (strcat "W" (nth 2 key))
                  z_str   (nth 4 key)
                  qty_str (rtos (/ (nth 1 rec) 1000.0) 2 2))
            (setq rows (append rows (list (if by_z
                                            (list (itoa stt) syst kind dim_str z_str "m" qty_str)
                                            (list (itoa stt) syst kind dim_str "m" qty_str))))
                  stt  (1+ stt))
          )
          (foreach rec sorted_f
            (setq key     (car rec)
                  syst    (nth 0 key)
                  kind    (_t4_kind_label (nth 1 key))
                  dim_str (if (/= (nth 3 key) "")
                            (strcat "W" (nth 2 key) "xW" (nth 3 key))
                            (strcat "W" (nth 2 key)))
                  z_str   (nth 4 key)
                  qty_str (itoa (nth 2 rec)))
            (setq rows (append rows (list (if by_z
                                            (list (itoa stt) syst kind dim_str z_str "Cai" qty_str)
                                            (list (itoa stt) syst kind dim_str "Cai" qty_str))))
                  stt  (1+ stt))
          )

          ;; In bảng ra Command Line / Text Window (F2)
;          (textscr)
;          (princ "\n================================================================================")
;          (princ "\n                  BANG THONG KE KHOI LUONG MANG DIEN (T4TK)                     ")
;          (princ "\n================================================================================")
;          (if by_z
 ;           (princ (strcat "\n" (_t4_pad "STT" 5) (_t4_pad "HE THONG" 10) (_t4_pad "HANG MUC" 23) (_t4_pad "KICH THUOC" 13) (_t4_pad "CAO DO Z" 12) (_t4_pad "DV" 6) "KHOI LUONG"))
 ;           (princ (strcat "\n" (_t4_pad "STT" 5) (_t4_pad "HE THONG" 10) (_t4_pad "HANG MUC" 24) (_t4_pad "KICH THUOC" 14) (_t4_pad "DV" 7) "KHOI LUONG"))
;          )
;          (princ "\n--------------------------------------------------------------------------------")
;          (foreach rec rows
;            (if by_z
;              (princ (strcat "\n" (_t4_pad (nth 0 rec) 5) (_t4_pad (nth 1 rec) 10) (_t4_pad (nth 2 rec) 23) (_t4_pad (nth 3 rec) 13) (_t4_pad (nth 4 rec) 12) (_t4_pad (nth 5 rec) 6) (nth 6 rec)))
;              (princ (strcat "\n" (_t4_pad (nth 0 rec) 5) (_t4_pad (nth 1 rec) 10) (_t4_pad (nth 2 rec) 24) (_t4_pad (nth 3 rec) 14) (_t4_pad (nth 4 rec) 7) (nth 5 rec)))
;            )
;          )
;          (princ "\n================================================================================")

          ;; Tùy chọn xuất bảng CAD hoặc file CSV
          (initget "Bang CSV Ca2 Thoat")
          (setq out_kw (getkword "\nXuat ket qua? [Bang/CSV/Ca2/Thoat] <Bang>: "))
          (if (not out_kw) (setq out_kw "Bang"))
          (if (member out_kw '("Bang" "Ca2"))
            (progn
              (setq pt_tbl (vl-catch-all-apply 'getpoint (list "\nChon diem chen bang thong ke: ")))
              (if (and pt_tbl (vl-consp pt_tbl) (_valid_pt pt_tbl))
                (if (_t4_insert_bom_table pt_tbl rows by_z)
                  (princ "\nDa chen bang thong ke vao ban ve.")
                  (princ "\nKhong tao duoc ACAD_TABLE tren phien ban CAD nay (ban co the chon xuat CSV).")
                )
              )
            )
          )
          (if (member out_kw '("CSV" "Ca2"))
            (_t4_export_bom_csv rows by_z)
          )
        )
      )
    )
    (princ "\nKhong co doi tuong nao trong ban ve.")
  )
  (princ)
)

(princ "\n[T4 PRO XDATA] Da tai thanh cong! Lenh: T4 (Ve) | T4E/T4M/T4S (Sua) | T4X (Xem XDATA) | T4Z (Doi cao do) | T4TK (Thong ke).")
(princ)
