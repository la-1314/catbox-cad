;;; =========================================================================
;;; 小猫多功能笔筒 (8mm桐木实木板 - 榫接+钉接 1:1 展开施工图)  v3 优化版
;;; 适用软件: AutoCAD / 中望CAD / 浩辰CAD
;;; 运行命令: CATBOX (单位: mm, 1:1比例, 4张A4图框)
;;; -------------------------------------------------------------------------
;;; v2 相对原版的改动:
;;;  1. 绘图方式: 全部改用 entmake 生成图元 (不再用 command), 速度快、不受命令行
;;;     干扰、不依赖对象捕捉, 三个 CAD 行为一致; 猫尾改用圆弧(bulge)表达。
;;;  2. 修复: 猫尾 P12 轮廓自相交(激光会切断) + 挂钩开口朝下(挂不住东西)。
;;;  3. 修复: 前脸板 P11 / 后背板 P13 斜边上的钉孔画到了零件外面。
;;;  4. 修复: 抽屉底板 142x105 与 32.5 高前板冲突 -> 改为 142x89 (夹在前后板之间)。
;;;  5. 修复: 底座顶板榫眼位置偏后 3mm, 导致猫身背板悬出底座 -> 榫眼前移 3mm。
;;;  6. 修复: 猫爪定位框 32x16 -> 32x8 (爪是立着粘的, 粘接面只有 8mm 厚)。
;;;  7. 补充: A4 图框内加 5mm 安全边线(可按 1:1 直接打印), 图层用 entmake 创建,
;;;     *error* 出错自动还原 OSMODE/CMDECHO/CLAYER; 图纸单位设为毫米(INSUNITS=4)。
;;;  8. v3: 猫尾改为可旋转(方案A 摩擦转轴) - P12 榫头改 D34 转盘+D5.3 轴孔,
;;;     P13 透榫眼改 D5.3 轴孔(中心距板底52mm, 离桌13.7mm), 加五金标注。
;;;  9. 修复: mk-poly 的 42(bulge) 组码必须逐顶点紧跟 10 组码, 原来整体塞在
;;;     末尾导致所有圆弧段丢失(S 形尾巴退化成折线)。
;;; =========================================================================

(defun c:CATBOX (/ *error* old_osmode old_cmdecho old_clayer)
  ;; ---- 出错处理: 还原系统变量 ----
  (defun *error* (msg)
    (if old_osmode (setvar "OSMODE" old_osmode))
    (if old_cmdecho (setvar "CMDECHO" old_cmdecho))
    (if old_clayer (setvar "CLAYER" old_clayer))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*QUIT*,*EXIT*")))
      (princ (strcat "\n[CATBOX] 出错, 已中止: " msg))
    )
    (princ)
  )

  (setq old_osmode (getvar "OSMODE")
        old_cmdecho (getvar "CMDECHO")
        old_clayer (getvar "CLAYER")
  )
  (setvar "OSMODE" 0)
  (setvar "CMDECHO" 0)
  (setvar "INSUNITS" 4)                 ; 图纸单位 = 毫米

  ;; =====================================================================
  ;; 通用函数
  ;; =====================================================================
  ;; 新建图层(已存在则跳过)并置为当前层
  (defun mk-layer (name color)
    (if (not (tblsearch "LAYER" name))
      (entmake (list '(0 . "LAYER")
                     '(100 . "AcDbSymbolTableRecord")
                     '(100 . "AcDbLayerTableRecord")
                     (cons 2 name)
                     '(70 . 0)
                     (cons 62 color)
                     '(6 . "Continuous")
               )
      )
    )
    (setvar "CLAYER" name)
  )

  ;; 直线
  (defun mk-line (lay p1 p2)
    (entmake (list '(0 . "LINE")
                   '(100 . "AcDbEntity")
                   (cons 8 lay)
                   '(100 . "AcDbLine")
                   (cons 10 p1)
                   (cons 11 p2)
             )
    )
  )

  ;; 多段线: pts = ((x y) 直线 或 (x y bulge) 圆弧段), closed = T/nil
  ;; 注意: 组码 42(bulge) 必须紧跟对应顶点的组码 10, 不能整体放在末尾,
  ;;       否则圆弧段会全部丢失(猫尾 S 形会变成折线)。
  (defun mk-poly (lay pts closed / vtx)
    (setq vtx
      (apply 'append
        (mapcar '(lambda (p)
                   (list (cons 10 (list (car p) (cadr p)))
                         (cons 42 (if (caddr p) (caddr p) 0.0)))
                 )
                pts
        )
      )
    )
    (entmake (append
               (list '(0 . "LWPOLYLINE")
                     '(100 . "AcDbEntity")
                     (cons 8 lay)
                     '(100 . "AcDbPolyline")
                     (cons 90 (length pts))
                     (cons 70 (if closed 1 0))
               )
               vtx
             )
    )
  )

  ;; 矩形(两点对角)
  (defun mk-rect (lay p1 p2 / x1 y1 x2 y2)
    (setq x1 (min (car p1) (car p2))
          y1 (min (cadr p1) (cadr p2))
          x2 (max (car p1) (car p2))
          y2 (max (cadr p1) (cadr p2))
    )
    (mk-poly lay (list (list x1 y1) (list x2 y1) (list x2 y2) (list x1 y2)) T)
  )

  ;; 圆
  (defun mk-circle (lay c r)
    (entmake (list '(0 . "CIRCLE")
                   '(100 . "AcDbEntity")
                   (cons 8 lay)
                   '(100 . "AcDbCircle")
                   (cons 10 c)
                   (cons 40 r)
             )
    )
  )

  ;; 单行文字
  (defun mk-text (lay p h txt)
    (entmake (list '(0 . "TEXT")
                   '(100 . "AcDbEntity")
                   (cons 8 lay)
                   '(100 . "AcDbText")
                   (cons 10 p)
                   (cons 40 h)
                   (cons 1 txt)
             )
    )
  )

  ;; 零件标注(字高3.2)
  (defun mk-label (x y txt)
    (mk-text "TEXT" (list x y) 3.2 txt)
  )

  ;; 十字预钻孔定位点(Ø1.0 钻头, 钉接防劈裂)
  (defun mk-cross (cx cy / s)
    (setq s 1.8)
    (mk-line "DRILL" (list (- cx s) cy) (list (+ cx s) cy))
    (mk-line "DRILL" (list cx (- cy s)) (list cx (+ cy s)))
  )

  ;; A4 图框: 210x297 纸边 + 5mm 内安全边(便于 1:1 打印)
  (defun mk-sheet (x y title)
    (mk-rect "A4_FRAME" (list x y) (list (+ x 210.0) (+ y 297.0)))
    (mk-rect "A4_FRAME" (list (+ x 5.0) (+ y 5.0)) (list (+ x 205.0) (+ y 292.0)))
    (mk-text "TEXT" (list (+ x 10.0) (+ y 287.0)) 4.0 title)
  )

  ;; 云朵猫爪(32x16, 平底朝下立着粘)
  (defun mk-paw (px py)
    (mk-poly "CUT"
      (list (list px py)
            (list (+ px 32.0) py)
            (list (+ px 32.0) (+ py 9.0))
            (list (+ px 28.0) (+ py 14.0))
            (list (+ px 22.0) (+ py 14.0))
            (list (+ px 20.0) (+ py 11.0))
            (list (+ px 18.0) (+ py 16.0))
            (list (+ px 14.0) (+ py 16.0))
            (list (+ px 12.0) (+ py 11.0))
            (list (+ px 10.0) (+ py 14.0))
            (list (+ px 4.0)  (+ py 14.0))
            (list px (+ py 9.0))
      )
      T
    )
  )

  ;; =====================================================================
  ;; 图层: 8灰=图框 7白=切割 4青=雕刻/定位 1红=钻孔 3绿=文字
  ;; =====================================================================
  (mk-layer "A4_FRAME" 8)
  (mk-layer "CUT"      7)
  (mk-layer "ENGRAVE"  4)
  (mk-layer "DRILL"    1)
  (mk-layer "TEXT"     3)

  ;; =====================================================================
  ;; 图纸 1 (A4-1): 底座顶板 & 底座底板
  ;; =====================================================================
  (mk-sheet 0.0 0.0 "SHEET 1/4 (A4 1:1) - BASE TOP & BOTTOM (8mm PAULOWNIA)")

  ;; [P1] 底座顶板 160x115 @ (25,162); 图中 y=162 为前边, y=277 为后边
  (mk-rect "CUT" '(25.0 162.0) '(185.0 277.0))
  ;; 笔筒底榫眼 x2 (8.3 x 20.3, 含0.3mm加工公差); 榫眼中心距后边 43mm
  ;; -> 猫身侧板后端距后边 8mm, 背板外表面与底座后边平齐
  (mk-rect "CUT" '(51.85 223.85) '(60.15 244.15))
  (mk-rect "CUT" '(149.85 223.85) '(158.15 244.15))
  ;; 猫爪粘接定位框 (爪立着粘, 粘接面 32x8)
  (mk-rect "ENGRAVE" '(62.0 172.0) '(94.0 180.0))
  (mk-rect "ENGRAVE" '(116.0 172.0) '(148.0 180.0))
  ;; 预钻钉孔 (距板边4mm)
  (foreach px '(35.0 70.0 105.0 140.0 175.0)
    (mk-cross px 273.0)                                 ; 后边 -> 底座背板
  )
  (foreach py '(172.0 205.0 238.0 268.0)
    (mk-cross 29.0 py)                                  ; 左边 -> 底座左侧板
    (mk-cross 181.0 py)                                 ; 右边 -> 底座右侧板
  )
  (mk-label 25.0 156.0 "P1: Base Top (160x115x8) x1 [With 2 Mortises]")

  ;; [P2] 底座底板 160x115 @ (25,30)
  (mk-rect "CUT" '(25.0 30.0) '(185.0 145.0))
  (foreach px '(35.0 70.0 105.0 140.0 175.0)
    (mk-cross px 141.0)
  )
  (foreach py '(40.0 73.0 106.0 136.0)
    (mk-cross 29.0 py)
    (mk-cross 181.0 py)
  )
  (mk-label 25.0 24.0 "P2: Base Bottom (160x115x8) x1")

  ;; =====================================================================
  ;; 图纸 2 (A4-2): 底座侧板/背板 + 抽屉四壁 + 猫爪/小鱼配件
  ;; =====================================================================
  (mk-sheet 230.0 0.0 "SHEET 2/4 (A4 1:1) - BASE WALLS, DRAWER WALLS & ACCESSORIES")

  ;; [P3] 底座背板 160x34 @ (245,246)
  (mk-rect "CUT" '(245.0 246.0) '(405.0 280.0))
  (mk-cross 249.0 255.0) (mk-cross 249.0 271.0)
  (mk-cross 401.0 255.0) (mk-cross 401.0 271.0)
  (mk-label 245.0 241.0 "P3: Base Back (160x34x8) x1")

  ;; [P4-L / P4-R] 底座左右侧板 107x34
  (mk-rect "CUT" '(245.0 200.0) '(352.0 234.0))
  (mk-label 245.0 195.0 "P4-L: Base Side Left (107x34x8) x1")

  (mk-rect "CUT" '(245.0 154.0) '(352.0 188.0))
  (mk-label 245.0 149.0 "P4-R: Base Side Right (107x34x8) x1")

  ;; [P5] 抽屉前板 142x32.5 @ (245,110)  (整高面板, 盖住底板前口)
  (mk-rect "CUT" '(245.0 110.0) '(387.0 142.5))
  (mk-cross 249.0 118.0) (mk-cross 249.0 134.0)
  (mk-cross 383.0 118.0) (mk-cross 383.0 134.0)
  (mk-cross 316.0 126.25)                              ; 小鱼拉手暗钉孔
  (mk-label 245.0 105.0 "P5: Drawer Front (142x32.5x8) x1")

  ;; [P6] 抽屉后板 142x32.5 @ (245,66)
  (mk-rect "CUT" '(245.0 66.0) '(387.0 98.5))
  (mk-cross 249.0 74.0) (mk-cross 249.0 90.0)
  (mk-cross 383.0 74.0) (mk-cross 383.0 90.0)
  (mk-label 245.0 61.0 "P6: Drawer Back (142x32.5x8) x1")

  ;; [P7-L / P7-R] 抽屉左右侧板 89x24.5 (夹在前后板之间, 立于底板上)
  (mk-rect "CUT" '(245.0 26.0) '(334.0 50.5))
  (mk-label 245.0 21.0 "P7-L: Drawer Side (89x24.5x8) x1")

  (mk-rect "CUT" '(342.0 26.0) '(431.0 50.5))
  (mk-label 342.0 21.0 "P7-R: Drawer Side (89x24.5x8) x1")

  ;; [P8] 云朵猫爪手机托挡 32x16 x2
  (mk-paw 370.0 216.0)
  (mk-paw 370.0 194.0)
  (mk-label 365.0 189.0 "P8: Cat Paws x2")

  ;; [P9] 小鱼拉手 36x18 @ (368,162)
  (mk-poly "CUT"
    '((368.0 171.0) (375.0 178.0) (385.0 180.0) (395.0 174.0)
      (404.0 179.0) (402.0 171.0) (404.0 163.0) (395.0 168.0)
      (385.0 162.0) (375.0 164.0)
    )
    T
  )
  (mk-circle "ENGRAVE" '(375.0 171.0) 1.5)             ; 鱼眼
  (mk-label 365.0 156.0 "P9: Fish Handle x1")

  ;; =====================================================================
  ;; 图纸 3 (A4-3): 抽屉底板 + 小猫前脸板 + S形猫尾挂钩
  ;; =====================================================================
  (mk-sheet 460.0 0.0 "SHEET 3/4 (A4 1:1) - DRAWER BOTTOM, CAT FRONT & TAIL HOOK")

  ;; [P10] 抽屉底板 142x89 @ (475,192)
  ;;  夹在前后板(各8mm)之间: 8+89+8 = 105 = 抽屉总深; 侧板立于其上
  (mk-rect "CUT" '(475.0 192.0) '(617.0 281.0))
  (foreach dx '(485.0 515.0 546.0 577.0 607.0)
    (mk-cross dx 196.0)                                 ; -> 抽屉前后板
    (mk-cross dx 277.0)
  )
  (foreach dy '(210.0 236.0 263.0)
    (mk-cross 479.0 dy)                                 ; -> 抽屉左右侧板
    (mk-cross 613.0 dy)
  )
  (mk-label 475.0 186.0 "P10: Drawer Bottom (142x89x8) x1")

  ;; [P11] 小猫前脸板 (下宽106, 上宽90, 斜高106.5 + 猫耳18) @ (470,30)
  ;;  板面后仰 atan(18/105)=9.73deg, 斜高 sqrt(105^2+18^2)=106.5
  (mk-poly "CUT"
    '((470.0 30.0)     ; 左下
      (576.0 30.0)     ; 右下
      (568.0 136.5)    ; 右肩
      (562.0 154.5)    ; 右耳尖
      (546.0 136.5)    ; 右耳内
      (500.0 136.5)    ; 左耳内
      (484.0 154.5)    ; 左耳尖
      (478.0 136.5)    ; 左肩
    )
    T
  )
  ;; 猫脸表情(雕刻层)
  (mk-circle "ENGRAVE" '(506.0 96.0) 2.5)              ; 左眼
  (mk-circle "ENGRAVE" '(540.0 96.0) 2.5)              ; 右眼
  (mk-poly "ENGRAVE"
    '((516.0 88.0) (519.0 84.0) (523.0 87.0) (527.0 84.0) (530.0 88.0))
    nil
  )                                                    ; w 形嘴
  (mk-line "ENGRAVE" '(487.0 88.0) '(497.0 86.0))      ; 左胡须
  (mk-line "ENGRAVE" '(486.0 81.0) '(496.0 81.0))
  (mk-line "ENGRAVE" '(549.0 86.0) '(559.0 88.0))      ; 右胡须
  (mk-line "ENGRAVE" '(550.0 81.0) '(560.0 81.0))
  ;; 钉孔: 沿斜边走, 始终距板边4mm(对准侧板前口中心)
  (foreach cy '(42.0 74.0 106.0 130.0)
    (mk-cross (+ 470.0 (* 8.0 (/ (- cy 30.0) 106.5)) 4.0) cy)
    (mk-cross (- 576.0 (* 8.0 (/ (- cy 30.0) 106.5)) 4.0) cy)
  )
  (mk-label 470.0 26.0 "P11: Cat Front (106/90x124.5x8) x1")
  (mk-label 470.0 21.5 "TIP: Bevel bottom edge 9.73deg to sit flush")

  ;; [P12] S形猫尾挂钩(可旋转) @ 转轴(599,47)
  ;;  根部为 D34 转盘, 中心 D5.3 轴孔, 配 M5x30 螺栓 + 尼龙垫圈 + 翼形螺母
  ;;  平贴在猫背板外表面绕轴 360 度旋转; 由内侧沉头安装, 面上无凸起
  ;;  尾端上翘, 挂钩开口朝上(可挂钥匙/耳机/袋带)
  (mk-poly "CUT"
    (list
      (list 599.00 64.00 -0.5489)     ; 榫肩上端 -> 尾根过渡弧
      (list 602.50 58.50  0.5489)
      (list 606.00 53.00  0.4142)     ; 尾带起点 -> 起翘弧
      (list 609.00 56.00  0.0000)
      (list 609.00 82.00 -0.6682)     ; 竖直段 -> 顶部外弧
      (list 636.31 93.31  0.6682)     ; -> 钩底内弧
      (list 646.56 97.56  0.0000)
      (list 646.56 109.56 -1.0000)    ; 尾尖圆头
      (list 658.56 109.56  0.0000)
      (list 658.56 97.56 -0.6682)
      (list 627.83 84.83  0.6682)
      (list 621.00 82.00  0.0000)
      (list 621.00 56.00 -0.4142)
      (list 606.00 41.00  0.5489)     ; 尾根下过渡弧
      (list 602.50 35.50 -0.5489)
      (list 599.00 30.00 -1.0000)     ; 榫肩下端 -> D34 转盘左半圆(过 582,47)
    )
    T
  )
  ;; 转轴孔 D5.3 (M5 螺栓, 中心在转盘圆心)
  (mk-circle "CUT" '(599.0 47.0) 2.65)
  (mk-label 587.0 24.0 "P12: Tail Hook (Pivot D34/D5.3) x1")
  ;; 五金与装配标注 (方案A: 摩擦转轴, 尾巴可 360 度定位)
  (mk-label 470.0 17.0 "HW: M5x30 bolt + D16 nylon washer + wing nut")
  (mk-label 470.0 12.5 "TIP: Counterbore bolt head from inner face, flush")
  (mk-label 470.0  8.0 "NOTE: Rotates 360 deg; hook usable +/-60deg from H")
  (mk-circle "ENGRAVE" '(656.0 15.0) 8.0)              ; D16 尼龙垫圈示意

  ;; =====================================================================
  ;; 图纸 4 (A4-4): 小猫后背板 (带转轴孔) + 小猫左右侧板 (带底榫)
  ;; =====================================================================
  (mk-sheet 690.0 0.0 "SHEET 4/4 (A4 1:1) - CAT BACK & SIDE WALLS (MORTISE/TENON+PIVOT)")

  ;; [P13] 小猫后背板 (下宽106, 上宽90, 高105) @ (705,175)
  (mk-poly "CUT"
    '((705.0 175.0) (811.0 175.0) (803.0 280.0) (713.0 280.0))
    T
  )
  ;; 猫尾转轴孔 D5.3 (中心距板底 52mm, M5 螺栓从内侧穿出锁翼形螺母)
  (mk-circle "CUT" '(758.0 227.0) 2.65)
  ;; 钉孔: 沿斜边走, 始终距板边4mm(对准侧板后口中心)
  (foreach cy '(187.0 218.0 249.0 273.0)
    (mk-cross (+ 705.0 (* 8.0 (/ (- cy 175.0) 105.0)) 4.0) cy)
    (mk-cross (- 811.0 (* 8.0 (/ (- cy 175.0) 105.0)) 4.0) cy)
  )
  (mk-label 705.0 169.0 "P13: Cat Back (106/90x105x8) x1 [Pivot D5.3]")
  (mk-label 705.0 164.0 "HW: M5x30 bolt from inside + D16 washer + wing nut")

  ;; [P14-L] 小猫左侧板 (前斜后直直角梯形 + 20x8mm底榫) @ (705,42)
  ;;  底榫位于底边正中(距后边25~45mm), 与底座顶板榫眼对应
  (mk-poly "CUT"
    '((705.0 42.0)     ; 后下角(直角)
      (730.0 42.0)     ; 底榫左肩
      (730.0 34.0)     ; 底榫左下
      (750.0 34.0)     ; 底榫右下
      (750.0 42.0)     ; 底榫右肩
      (775.0 42.0)     ; 前下角(深70mm)
      (757.0 147.0)    ; 前上角(后倾18mm, 顶深52mm)
      (705.0 147.0)    ; 后上角(高105mm)
    )
    T
  )
  (mk-label 705.0 24.0 "P14-L: Cat Side Left (70/52x105x8) x1")

  ;; [P14-R] 小猫右侧板 (镜像 + 20x8mm底榫) @ (795,42)
  (mk-poly "CUT"
    '((795.0 42.0)     ; 前下角
      (820.0 42.0)     ; 底榫左肩
      (820.0 34.0)     ; 底榫左下
      (840.0 34.0)     ; 底榫右下
      (840.0 42.0)     ; 底榫右肩
      (865.0 42.0)     ; 后下角(直角)
      (865.0 147.0)    ; 后上角
      (813.0 147.0)    ; 前上角
    )
    T
  )
  (mk-label 795.0 24.0 "P14-R: Cat Side Right (70/52x105x8) x1")

  ;; ---- 显示全图, 还原系统变量 ----
  (command "_.ZOOM" "_E")
  (setvar "CLAYER" old_clayer)
  (setvar "OSMODE" old_osmode)
  (setvar "CMDECHO" old_cmdecho)
  (princ "\n[完成] 小猫笔筒 1:1 展开施工图已生成 (4张A4图框, 14种零件)。")
  (princ "\n       图层: CUT=切割  ENGRAVE=雕刻/定位  DRILL=钻孔  TEXT=标注")
  (princ)
)
