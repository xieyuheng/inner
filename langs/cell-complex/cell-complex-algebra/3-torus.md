# 3-torus

```meta-lisp
; ============================================================
; 3-torus T3 标准 CW 分解的完整 sexp 数据集
; tag 本身作为 head: complex / cell / boundary / attach
; 负方向通过端点槽位交叉 attach 表达
; 未显式写 (complex 'ends-...) 等，按原语法 boundary 隐式建立边界 complex
; ============================================================

; ---------- 外层 complex 与 cells ----------
(complex 'T3)

(cell 'v 0 'T3)

(cell 'a 1 'T3)
(cell 'b 1 'T3)
(cell 'c 1 'T3)

(cell 'ab 2 'T3)
(cell 'ac 2 'T3)
(cell 'bc 2 'T3)

(cell 'abc 3 'T3)

; ---------- 1-cell a 的 boundary ----------
(boundary 'a 'ends-a)
(cell 's-a 0 'ends-a)
(cell 'e-a 0 'ends-a)
(attach 's-a 'v)
(attach 'e-a 'v)

; ---------- 1-cell b 的 boundary ----------
(boundary 'b 'ends-b)
(cell 's-b 0 'ends-b)
(cell 'e-b 0 'ends-b)
(attach 's-b 'v)
(attach 'e-b 'v)

; ---------- 1-cell c 的 boundary ----------
(boundary 'c 'ends-c)
(cell 's-c 0 'ends-c)
(cell 'e-c 0 'ends-c)
(attach 's-c 'v)
(attach 'e-c 'v)

; ============================================================
; 2-cell ab 的 4-gon boundary 与 attach
; 循环: a, b, -a, -b
; ============================================================
(boundary 'ab 'gon-ab)

(cell 'ab-p1 0 'gon-ab)
(cell 'ab-p2 0 'gon-ab)
(cell 'ab-p3 0 'gon-ab)
(cell 'ab-p4 0 'gon-ab)

(cell 'ab-e12 1 'gon-ab)
(cell 'ab-e23 1 'gon-ab)
(cell 'ab-e34 1 'gon-ab)
(cell 'ab-e41 1 'gon-ab)

(boundary 'ab-e12 'ends-ab-e12)
(cell 's-ab-e12 0 'ends-ab-e12)
(cell 'e-ab-e12 0 'ends-ab-e12)

(boundary 'ab-e23 'ends-ab-e23)
(cell 's-ab-e23 0 'ends-ab-e23)
(cell 'e-ab-e23 0 'ends-ab-e23)

(boundary 'ab-e34 'ends-ab-e34)
(cell 's-ab-e34 0 'ends-ab-e34)
(cell 'e-ab-e34 0 'ends-ab-e34)

(boundary 'ab-e41 'ends-ab-e41)
(cell 's-ab-e41 0 'ends-ab-e41)
(cell 'e-ab-e41 0 'ends-ab-e41)

; ab 4-gon 内部端点粘到 4-gon 顶点
(attach 's-ab-e12 'ab-p1)
(attach 'e-ab-e12 'ab-p2)
(attach 's-ab-e23 'ab-p2)
(attach 'e-ab-e23 'ab-p3)
(attach 's-ab-e34 'ab-p3)
(attach 'e-ab-e34 'ab-p4)
(attach 's-ab-e41 'ab-p4)
(attach 'e-ab-e41 'ab-p1)

; ab 4-gon 顶点粘到外层 v
(attach 'ab-p1 'v)
(attach 'ab-p2 'v)
(attach 'ab-p3 'v)
(attach 'ab-p4 'v)

; ab 4-gon 边粘到外层 a,b,-a,-b
(attach 'ab-e12 'a)
(attach 's-ab-e12 's-a)
(attach 'e-ab-e12 'e-a)

(attach 'ab-e23 'b)
(attach 's-ab-e23 's-b)
(attach 'e-ab-e23 'e-b)

(attach 'ab-e34 'a)
(attach 's-ab-e34 'e-a)
(attach 'e-ab-e34 's-a)

(attach 'ab-e41 'b)
(attach 's-ab-e41 'e-b)
(attach 'e-ab-e41 's-b)

; ============================================================
; 2-cell ac 的 4-gon boundary 与 attach
; 循环: a, c, -a, -c
; ============================================================
(boundary 'ac 'gon-ac)

(cell 'ac-p1 0 'gon-ac)
(cell 'ac-p2 0 'gon-ac)
(cell 'ac-p3 0 'gon-ac)
(cell 'ac-p4 0 'gon-ac)

(cell 'ac-e12 1 'gon-ac)
(cell 'ac-e23 1 'gon-ac)
(cell 'ac-e34 1 'gon-ac)
(cell 'ac-e41 1 'gon-ac)

(boundary 'ac-e12 'ends-ac-e12)
(cell 's-ac-e12 0 'ends-ac-e12)
(cell 'e-ac-e12 0 'ends-ac-e12)

(boundary 'ac-e23 'ends-ac-e23)
(cell 's-ac-e23 0 'ends-ac-e23)
(cell 'e-ac-e23 0 'ends-ac-e23)

(boundary 'ac-e34 'ends-ac-e34)
(cell 's-ac-e34 0 'ends-ac-e34)
(cell 'e-ac-e34 0 'ends-ac-e34)

(boundary 'ac-e41 'ends-ac-e41)
(cell 's-ac-e41 0 'ends-ac-e41)
(cell 'e-ac-e41 0 'ends-ac-e41)

; ac 4-gon 内部端点
(attach 's-ac-e12 'ac-p1)
(attach 'e-ac-e12 'ac-p2)
(attach 's-ac-e23 'ac-p2)
(attach 'e-ac-e23 'ac-p3)
(attach 's-ac-e34 'ac-p3)
(attach 'e-ac-e34 'ac-p4)
(attach 's-ac-e41 'ac-p4)
(attach 'e-ac-e41 'ac-p1)

; ac 4-gon 顶点
(attach 'ac-p1 'v)
(attach 'ac-p2 'v)
(attach 'ac-p3 'v)
(attach 'ac-p4 'v)

; ac 4-gon 边粘到 a,c,-a,-c
(attach 'ac-e12 'a)
(attach 's-ac-e12 's-a)
(attach 'e-ac-e12 'e-a)

(attach 'ac-e23 'c)
(attach 's-ac-e23 's-c)
(attach 'e-ac-e23 'e-c)

(attach 'ac-e34 'a)
(attach 's-ac-e34 'e-a)
(attach 'e-ac-e34 's-a)

(attach 'ac-e41 'c)
(attach 's-ac-e41 'e-c)
(attach 'e-ac-e41 's-c)

; ============================================================
; 2-cell bc 的 4-gon boundary 与 attach
; 循环: b, c, -b, -c
; ============================================================
(boundary 'bc 'gon-bc)

(cell 'bc-p1 0 'gon-bc)
(cell 'bc-p2 0 'gon-bc)
(cell 'bc-p3 0 'gon-bc)
(cell 'bc-p4 0 'gon-bc)

(cell 'bc-e12 1 'gon-bc)
(cell 'bc-e23 1 'gon-bc)
(cell 'bc-e34 1 'gon-bc)
(cell 'bc-e41 1 'gon-bc)

(boundary 'bc-e12 'ends-bc-e12)
(cell 's-bc-e12 0 'ends-bc-e12)
(cell 'e-bc-e12 0 'ends-bc-e12)

(boundary 'bc-e23 'ends-bc-e23)
(cell 's-bc-e23 0 'ends-bc-e23)
(cell 'e-bc-e23 0 'ends-bc-e23)

(boundary 'bc-e34 'ends-bc-e34)
(cell 's-bc-e34 0 'ends-bc-e34)
(cell 'e-bc-e34 0 'ends-bc-e34)

(boundary 'bc-e41 'ends-bc-e41)
(cell 's-bc-e41 0 'ends-bc-e41)
(cell 'e-bc-e41 0 'ends-bc-e41)

; bc 4-gon 内部端点
(attach 's-bc-e12 'bc-p1)
(attach 'e-bc-e12 'bc-p2)
(attach 's-bc-e23 'bc-p2)
(attach 'e-bc-e23 'bc-p3)
(attach 's-bc-e34 'bc-p3)
(attach 'e-bc-e34 'bc-p4)
(attach 's-bc-e41 'bc-p4)
(attach 'e-bc-e41 'bc-p1)

; bc 4-gon 顶点
(attach 'bc-p1 'v)
(attach 'bc-p2 'v)
(attach 'bc-p3 'v)
(attach 'bc-p4 'v)

; bc 4-gon 边粘到 b,c,-b,-c
(attach 'bc-e12 'b)
(attach 's-bc-e12 's-b)
(attach 'e-bc-e12 'e-b)

(attach 'bc-e23 'c)
(attach 's-bc-e23 's-c)
(attach 'e-bc-e23 'e-c)

(attach 'bc-e34 'b)
(attach 's-bc-e34 'e-b)
(attach 'e-bc-e34 's-b)

(attach 'bc-e41 'c)
(attach 's-bc-e41 'e-c)
(attach 'e-bc-e41 's-c)

; ============================================================
; 3-cell abc 的 cube boundary: 顶点、边
; ============================================================
(boundary 'abc 'cube-bdry)

; ---------- cube 8 个顶点 ----------
(cell 'cv-000 0 'cube-bdry)
(cell 'cv-001 0 'cube-bdry)
(cell 'cv-010 0 'cube-bdry)
(cell 'cv-011 0 'cube-bdry)
(cell 'cv-100 0 'cube-bdry)
(cell 'cv-101 0 'cube-bdry)
(cell 'cv-110 0 'cube-bdry)
(cell 'cv-111 0 'cube-bdry)

(attach 'cv-000 'v)
(attach 'cv-001 'v)
(attach 'cv-010 'v)
(attach 'cv-011 'v)
(attach 'cv-100 'v)
(attach 'cv-101 'v)
(attach 'cv-110 'v)
(attach 'cv-111 'v)

; ---------- cube 12 条边: x 方向 ----------
(cell 'cx-00 1 'cube-bdry)
(boundary 'cx-00 'ends-cx-00)
(cell 's-cx-00 0 'ends-cx-00)
(cell 'e-cx-00 0 'ends-cx-00)
(attach 's-cx-00 'cv-000)
(attach 'e-cx-00 'cv-100)
(attach 'cx-00 'a)
(attach 's-cx-00 's-a)
(attach 'e-cx-00 'e-a)

(cell 'cx-01 1 'cube-bdry)
(boundary 'cx-01 'ends-cx-01)
(cell 's-cx-01 0 'ends-cx-01)
(cell 'e-cx-01 0 'ends-cx-01)
(attach 's-cx-01 'cv-001)
(attach 'e-cx-01 'cv-101)
(attach 'cx-01 'a)
(attach 's-cx-01 's-a)
(attach 'e-cx-01 'e-a)

(cell 'cx-10 1 'cube-bdry)
(boundary 'cx-10 'ends-cx-10)
(cell 's-cx-10 0 'ends-cx-10)
(cell 'e-cx-10 0 'ends-cx-10)
(attach 's-cx-10 'cv-010)
(attach 'e-cx-10 'cv-110)
(attach 'cx-10 'a)
(attach 's-cx-10 's-a)
(attach 'e-cx-10 'e-a)

(cell 'cx-11 1 'cube-bdry)
(boundary 'cx-11 'ends-cx-11)
(cell 's-cx-11 0 'ends-cx-11)
(cell 'e-cx-11 0 'ends-cx-11)
(attach 's-cx-11 'cv-011)
(attach 'e-cx-11 'cv-111)
(attach 'cx-11 'a)
(attach 's-cx-11 's-a)
(attach 'e-cx-11 'e-a)

; ---------- cube 12 条边: y 方向 ----------
(cell 'cy-00 1 'cube-bdry)
(boundary 'cy-00 'ends-cy-00)
(cell 's-cy-00 0 'ends-cy-00)
(cell 'e-cy-00 0 'ends-cy-00)
(attach 's-cy-00 'cv-000)
(attach 'e-cy-00 'cv-010)
(attach 'cy-00 'b)
(attach 's-cy-00 's-b)
(attach 'e-cy-00 'e-b)

(cell 'cy-01 1 'cube-bdry)
(boundary 'cy-01 'ends-cy-01)
(cell 's-cy-01 0 'ends-cy-01)
(cell 'e-cy-01 0 'ends-cy-01)
(attach 's-cy-01 'cv-001)
(attach 'e-cy-01 'cv-011)
(attach 'cy-01 'b)
(attach 's-cy-01 's-b)
(attach 'e-cy-01 'e-b)

(cell 'cy-10 1 'cube-bdry)
(boundary 'cy-10 'ends-cy-10)
(cell 's-cy-10 0 'ends-cy-10)
(cell 'e-cy-10 0 'ends-cy-10)
(attach 's-cy-10 'cv-100)
(attach 'e-cy-10 'cv-110)
(attach 'cy-10 'b)
(attach 's-cy-10 's-b)
(attach 'e-cy-10 'e-b)

(cell 'cy-11 1 'cube-bdry)
(boundary 'cy-11 'ends-cy-11)
(cell 's-cy-11 0 'ends-cy-11)
(cell 'e-cy-11 0 'ends-cy-11)
(attach 's-cy-11 'cv-101)
(attach 'e-cy-11 'cv-111)
(attach 'cy-11 'b)
(attach 's-cy-11 's-b)
(attach 'e-cy-11 'e-b)

; ---------- cube 12 条边: z 方向 ----------
(cell 'cz-00 1 'cube-bdry)
(boundary 'cz-00 'ends-cz-00)
(cell 's-cz-00 0 'ends-cz-00)
(cell 'e-cz-00 0 'ends-cz-00)
(attach 's-cz-00 'cv-000)
(attach 'e-cz-00 'cv-001)
(attach 'cz-00 'c)
(attach 's-cz-00 's-c)
(attach 'e-cz-00 'e-c)

(cell 'cz-01 1 'cube-bdry)
(boundary 'cz-01 'ends-cz-01)
(cell 's-cz-01 0 'ends-cz-01)
(cell 'e-cz-01 0 'ends-cz-01)
(attach 's-cz-01 'cv-010)
(attach 'e-cz-01 'cv-011)
(attach 'cz-01 'c)
(attach 's-cz-01 's-c)
(attach 'e-cz-01 'e-c)

(cell 'cz-10 1 'cube-bdry)
(boundary 'cz-10 'ends-cz-10)
(cell 's-cz-10 0 'ends-cz-10)
(cell 'e-cz-10 0 'ends-cz-10)
(attach 's-cz-10 'cv-100)
(attach 'e-cz-10 'cv-101)
(attach 'cz-10 'c)
(attach 's-cz-10 's-c)
(attach 'e-cz-10 'e-c)

(cell 'cz-11 1 'cube-bdry)
(boundary 'cz-11 'ends-cz-11)
(cell 's-cz-11 0 'ends-cz-11)
(cell 'e-cz-11 0 'ends-cz-11)
(attach 's-cz-11 'cv-110)
(attach 'e-cz-11 'cv-111)
(attach 'cz-11 'c)
(attach 's-cz-11 's-c)
(attach 'e-cz-11 'e-c)

; ============================================================
; face fx0
; 顶点: cv-000, cv-010, cv-011, cv-001
; cube 边循环: cy-00+, cz-01+, cy-01-, cz-00-
; 外层目标: bc+
; ============================================================
(cell 'fx0 2 'cube-bdry)
(boundary 'fx0 'gon-fx0)

(cell 'fx0-p1 0 'gon-fx0)
(cell 'fx0-p2 0 'gon-fx0)
(cell 'fx0-p3 0 'gon-fx0)
(cell 'fx0-p4 0 'gon-fx0)

(cell 'fx0-e12 1 'gon-fx0)
(cell 'fx0-e23 1 'gon-fx0)
(cell 'fx0-e34 1 'gon-fx0)
(cell 'fx0-e41 1 'gon-fx0)

(boundary 'fx0-e12 'ends-fx0-e12)
(cell 's-fx0-e12 0 'ends-fx0-e12)
(cell 'e-fx0-e12 0 'ends-fx0-e12)

(boundary 'fx0-e23 'ends-fx0-e23)
(cell 's-fx0-e23 0 'ends-fx0-e23)
(cell 'e-fx0-e23 0 'ends-fx0-e23)

(boundary 'fx0-e34 'ends-fx0-e34)
(cell 's-fx0-e34 0 'ends-fx0-e34)
(cell 'e-fx0-e34 0 'ends-fx0-e34)

(boundary 'fx0-e41 'ends-fx0-e41)
(cell 's-fx0-e41 0 'ends-fx0-e41)
(cell 'e-fx0-e41 0 'ends-fx0-e41)

(attach 's-fx0-e12 'fx0-p1)
(attach 'e-fx0-e12 'fx0-p2)
(attach 's-fx0-e23 'fx0-p2)
(attach 'e-fx0-e23 'fx0-p3)
(attach 's-fx0-e34 'fx0-p3)
(attach 'e-fx0-e34 'fx0-p4)
(attach 's-fx0-e41 'fx0-p4)
(attach 'e-fx0-e41 'fx0-p1)

(attach 'fx0-p1 'cv-000)
(attach 'fx0-p2 'cv-010)
(attach 'fx0-p3 'cv-011)
(attach 'fx0-p4 'cv-001)

(attach 'fx0-e12 'cy-00)
(attach 's-fx0-e12 's-cy-00)
(attach 'e-fx0-e12 'e-cy-00)

(attach 'fx0-e23 'cz-01)
(attach 's-fx0-e23 's-cz-01)
(attach 'e-fx0-e23 'e-cz-01)

(attach 'fx0-e34 'cy-01)
(attach 's-fx0-e34 'e-cy-01)
(attach 'e-fx0-e34 's-cy-01)

(attach 'fx0-e41 'cz-00)
(attach 's-fx0-e41 'e-cz-00)
(attach 'e-fx0-e41 's-cz-00)

(attach 'fx0 'bc)
(attach 'fx0-p1 'bc-p1)
(attach 'fx0-p2 'bc-p2)
(attach 'fx0-p3 'bc-p3)
(attach 'fx0-p4 'bc-p4)

(attach 'fx0-e12 'bc-e12)
(attach 's-fx0-e12 's-bc-e12)
(attach 'e-fx0-e12 'e-bc-e12)

(attach 'fx0-e23 'bc-e23)
(attach 's-fx0-e23 's-bc-e23)
(attach 'e-fx0-e23 'e-bc-e23)

(attach 'fx0-e34 'bc-e34)
(attach 's-fx0-e34 's-bc-e34)
(attach 'e-fx0-e34 'e-bc-e34)

(attach 'fx0-e41 'bc-e41)
(attach 's-fx0-e41 's-bc-e41)
(attach 'e-fx0-e41 'e-bc-e41)

; ============================================================
; face fx1
; 顶点: cv-100, cv-110, cv-111, cv-101
; cube 边循环: cy-10+, cz-11+, cy-11-, cz-10-
; 外层目标: bc-
; ============================================================
(cell 'fx1 2 'cube-bdry)
(boundary 'fx1 'gon-fx1)

(cell 'fx1-p1 0 'gon-fx1)
(cell 'fx1-p2 0 'gon-fx1)
(cell 'fx1-p3 0 'gon-fx1)
(cell 'fx1-p4 0 'gon-fx1)

(cell 'fx1-e12 1 'gon-fx1)
(cell 'fx1-e23 1 'gon-fx1)
(cell 'fx1-e34 1 'gon-fx1)
(cell 'fx1-e41 1 'gon-fx1)

(boundary 'fx1-e12 'ends-fx1-e12)
(cell 's-fx1-e12 0 'ends-fx1-e12)
(cell 'e-fx1-e12 0 'ends-fx1-e12)

(boundary 'fx1-e23 'ends-fx1-e23)
(cell 's-fx1-e23 0 'ends-fx1-e23)
(cell 'e-fx1-e23 0 'ends-fx1-e23)

(boundary 'fx1-e34 'ends-fx1-e34)
(cell 's-fx1-e34 0 'ends-fx1-e34)
(cell 'e-fx1-e34 0 'ends-fx1-e34)

(boundary 'fx1-e41 'ends-fx1-e41)
(cell 's-fx1-e41 0 'ends-fx1-e41)
(cell 'e-fx1-e41 0 'ends-fx1-e41)

(attach 's-fx1-e12 'fx1-p1)
(attach 'e-fx1-e12 'fx1-p2)
(attach 's-fx1-e23 'fx1-p2)
(attach 'e-fx1-e23 'fx1-p3)
(attach 's-fx1-e34 'fx1-p3)
(attach 'e-fx1-e34 'fx1-p4)
(attach 's-fx1-e41 'fx1-p4)
(attach 'e-fx1-e41 'fx1-p1)

(attach 'fx1-p1 'cv-100)
(attach 'fx1-p2 'cv-110)
(attach 'fx1-p3 'cv-111)
(attach 'fx1-p4 'cv-101)

(attach 'fx1-e12 'cy-10)
(attach 's-fx1-e12 's-cy-10)
(attach 'e-fx1-e12 'e-cy-10)

(attach 'fx1-e23 'cz-11)
(attach 's-fx1-e23 's-cz-11)
(attach 'e-fx1-e23 'e-cz-11)

(attach 'fx1-e34 'cy-11)
(attach 's-fx1-e34 'e-cy-11)
(attach 'e-fx1-e34 's-cy-11)

(attach 'fx1-e41 'cz-10)
(attach 's-fx1-e41 'e-cz-10)
(attach 'e-fx1-e41 's-cz-10)

(attach 'fx1 'bc)
(attach 'fx1-p1 'bc-p1)
(attach 'fx1-p2 'bc-p4)
(attach 'fx1-p3 'bc-p3)
(attach 'fx1-p4 'bc-p2)

(attach 'fx1-e12 'bc-e41)
(attach 's-fx1-e12 'e-bc-e41)
(attach 'e-fx1-e12 's-bc-e41)

(attach 'fx1-e23 'bc-e34)
(attach 's-fx1-e23 'e-bc-e34)
(attach 'e-fx1-e23 's-bc-e34)

(attach 'fx1-e34 'bc-e23)
(attach 's-fx1-e34 'e-bc-e23)
(attach 'e-fx1-e34 's-bc-e23)

(attach 'fx1-e41 'bc-e12)
(attach 's-fx1-e41 'e-bc-e12)
(attach 'e-fx1-e41 's-bc-e12)

; ============================================================
; face fy0
; 顶点: cv-000, cv-100, cv-101, cv-001
; cube 边循环: cx-00+, cz-10+, cx-01-, cz-00-
; 外层目标: ac+
; ============================================================
(cell 'fy0 2 'cube-bdry)
(boundary 'fy0 'gon-fy0)

(cell 'fy0-p1 0 'gon-fy0)
(cell 'fy0-p2 0 'gon-fy0)
(cell 'fy0-p3 0 'gon-fy0)
(cell 'fy0-p4 0 'gon-fy0)

(cell 'fy0-e12 1 'gon-fy0)
(cell 'fy0-e23 1 'gon-fy0)
(cell 'fy0-e34 1 'gon-fy0)
(cell 'fy0-e41 1 'gon-fy0)

(boundary 'fy0-e12 'ends-fy0-e12)
(cell 's-fy0-e12 0 'ends-fy0-e12)
(cell 'e-fy0-e12 0 'ends-fy0-e12)

(boundary 'fy0-e23 'ends-fy0-e23)
(cell 's-fy0-e23 0 'ends-fy0-e23)
(cell 'e-fy0-e23 0 'ends-fy0-e23)

(boundary 'fy0-e34 'ends-fy0-e34)
(cell 's-fy0-e34 0 'ends-fy0-e34)
(cell 'e-fy0-e34 0 'ends-fy0-e34)

(boundary 'fy0-e41 'ends-fy0-e41)
(cell 's-fy0-e41 0 'ends-fy0-e41)
(cell 'e-fy0-e41 0 'ends-fy0-e41)

(attach 's-fy0-e12 'fy0-p1)
(attach 'e-fy0-e12 'fy0-p2)
(attach 's-fy0-e23 'fy0-p2)
(attach 'e-fy0-e23 'fy0-p3)
(attach 's-fy0-e34 'fy0-p3)
(attach 'e-fy0-e34 'fy0-p4)
(attach 's-fy0-e41 'fy0-p4)
(attach 'e-fy0-e41 'fy0-p1)

(attach 'fy0-p1 'cv-000)
(attach 'fy0-p2 'cv-100)
(attach 'fy0-p3 'cv-101)
(attach 'fy0-p4 'cv-001)

(attach 'fy0-e12 'cx-00)
(attach 's-fy0-e12 's-cx-00)
(attach 'e-fy0-e12 'e-cx-00)

(attach 'fy0-e23 'cz-10)
(attach 's-fy0-e23 's-cz-10)
(attach 'e-fy0-e23 'e-cz-10)

(attach 'fy0-e34 'cx-01)
(attach 's-fy0-e34 'e-cx-01)
(attach 'e-fy0-e34 's-cx-01)

(attach 'fy0-e41 'cz-00)
(attach 's-fy0-e41 'e-cz-00)
(attach 'e-fy0-e41 's-cz-00)

(attach 'fy0 'ac)
(attach 'fy0-p1 'ac-p1)
(attach 'fy0-p2 'ac-p2)
(attach 'fy0-p3 'ac-p3)
(attach 'fy0-p4 'ac-p4)

(attach 'fy0-e12 'ac-e12)
(attach 's-fy0-e12 's-ac-e12)
(attach 'e-fy0-e12 'e-ac-e12)

(attach 'fy0-e23 'ac-e23)
(attach 's-fy0-e23 's-ac-e23)
(attach 'e-fy0-e23 'e-ac-e23)

(attach 'fy0-e34 'ac-e34)
(attach 's-fy0-e34 's-ac-e34)
(attach 'e-fy0-e34 'e-ac-e34)

(attach 'fy0-e41 'ac-e41)
(attach 's-fy0-e41 's-ac-e41)
(attach 'e-fy0-e41 'e-ac-e41)

; ============================================================
; face fy1
; 顶点: cv-010, cv-110, cv-111, cv-011
; cube 边循环: cx-10+, cz-11+, cx-11-, cz-01-
; 外层目标: ac-
; ============================================================
(cell 'fy1 2 'cube-bdry)
(boundary 'fy1 'gon-fy1)

(cell 'fy1-p1 0 'gon-fy1)
(cell 'fy1-p2 0 'gon-fy1)
(cell 'fy1-p3 0 'gon-fy1)
(cell 'fy1-p4 0 'gon-fy1)

(cell 'fy1-e12 1 'gon-fy1)
(cell 'fy1-e23 1 'gon-fy1)
(cell 'fy1-e34 1 'gon-fy1)
(cell 'fy1-e41 1 'gon-fy1)

(boundary 'fy1-e12 'ends-fy1-e12)
(cell 's-fy1-e12 0 'ends-fy1-e12)
(cell 'e-fy1-e12 0 'ends-fy1-e12)

(boundary 'fy1-e23 'ends-fy1-e23)
(cell 's-fy1-e23 0 'ends-fy1-e23)
(cell 'e-fy1-e23 0 'ends-fy1-e23)

(boundary 'fy1-e34 'ends-fy1-e34)
(cell 's-fy1-e34 0 'ends-fy1-e34)
(cell 'e-fy1-e34 0 'ends-fy1-e34)

(boundary 'fy1-e41 'ends-fy1-e41)
(cell 's-fy1-e41 0 'ends-fy1-e41)
(cell 'e-fy1-e41 0 'ends-fy1-e41)

(attach 's-fy1-e12 'fy1-p1)
(attach 'e-fy1-e12 'fy1-p2)
(attach 's-fy1-e23 'fy1-p2)
(attach 'e-fy1-e23 'fy1-p3)
(attach 's-fy1-e34 'fy1-p3)
(attach 'e-fy1-e34 'fy1-p4)
(attach 's-fy1-e41 'fy1-p4)
(attach 'e-fy1-e41 'fy1-p1)

(attach 'fy1-p1 'cv-010)
(attach 'fy1-p2 'cv-110)
(attach 'fy1-p3 'cv-111)
(attach 'fy1-p4 'cv-011)

(attach 'fy1-e12 'cx-10)
(attach 's-fy1-e12 's-cx-10)
(attach 'e-fy1-e12 'e-cx-10)

(attach 'fy1-e23 'cz-11)
(attach 's-fy1-e23 's-cz-11)
(attach 'e-fy1-e23 'e-cz-11)

(attach 'fy1-e34 'cx-11)
(attach 's-fy1-e34 'e-cx-11)
(attach 'e-fy1-e34 's-cx-11)

(attach 'fy1-e41 'cz-01)
(attach 's-fy1-e41 'e-cz-01)
(attach 'e-fy1-e41 's-cz-01)

(attach 'fy1 'ac)
(attach 'fy1-p1 'ac-p1)
(attach 'fy1-p2 'ac-p4)
(attach 'fy1-p3 'ac-p3)
(attach 'fy1-p4 'ac-p2)

(attach 'fy1-e12 'ac-e41)
(attach 's-fy1-e12 'e-ac-e41)
(attach 'e-fy1-e12 's-ac-e41)

(attach 'fy1-e23 'ac-e34)
(attach 's-fy1-e23 'e-ac-e34)
(attach 'e-fy1-e23 's-ac-e34)

(attach 'fy1-e34 'ac-e23)
(attach 's-fy1-e34 'e-ac-e23)
(attach 'e-fy1-e34 's-ac-e23)

(attach 'fy1-e41 'ac-e12)
(attach 's-fy1-e41 'e-ac-e12)
(attach 'e-fy1-e41 's-ac-e12)

; ============================================================
; face fz0
; 顶点: cv-000, cv-100, cv-110, cv-010
; cube 边循环: cx-00+, cy-10+, cx-10-, cy-00-
; 外层目标: ab+
; ============================================================
(cell 'fz0 2 'cube-bdry)
(boundary 'fz0 'gon-fz0)

(cell 'fz0-p1 0 'gon-fz0)
(cell 'fz0-p2 0 'gon-fz0)
(cell 'fz0-p3 0 'gon-fz0)
(cell 'fz0-p4 0 'gon-fz0)

(cell 'fz0-e12 1 'gon-fz0)
(cell 'fz0-e23 1 'gon-fz0)
(cell 'fz0-e34 1 'gon-fz0)
(cell 'fz0-e41 1 'gon-fz0)

(boundary 'fz0-e12 'ends-fz0-e12)
(cell 's-fz0-e12 0 'ends-fz0-e12)
(cell 'e-fz0-e12 0 'ends-fz0-e12)

(boundary 'fz0-e23 'ends-fz0-e23)
(cell 's-fz0-e23 0 'ends-fz0-e23)
(cell 'e-fz0-e23 0 'ends-fz0-e23)

(boundary 'fz0-e34 'ends-fz0-e34)
(cell 's-fz0-e34 0 'ends-fz0-e34)
(cell 'e-fz0-e34 0 'ends-fz0-e34)

(boundary 'fz0-e41 'ends-fz0-e41)
(cell 's-fz0-e41 0 'ends-fz0-e41)
(cell 'e-fz0-e41 0 'ends-fz0-e41)

(attach 's-fz0-e12 'fz0-p1)
(attach 'e-fz0-e12 'fz0-p2)
(attach 's-fz0-e23 'fz0-p2)
(attach 'e-fz0-e23 'fz0-p3)
(attach 's-fz0-e34 'fz0-p3)
(attach 'e-fz0-e34 'fz0-p4)
(attach 's-fz0-e41 'fz0-p4)
(attach 'e-fz0-e41 'fz0-p1)

(attach 'fz0-p1 'cv-000)
(attach 'fz0-p2 'cv-100)
(attach 'fz0-p3 'cv-110)
(attach 'fz0-p4 'cv-010)

(attach 'fz0-e12 'cx-00)
(attach 's-fz0-e12 's-cx-00)
(attach 'e-fz0-e12 'e-cx-00)

(attach 'fz0-e23 'cy-10)
(attach 's-fz0-e23 's-cy-10)
(attach 'e-fz0-e23 'e-cy-10)

(attach 'fz0-e34 'cx-10)
(attach 's-fz0-e34 'e-cx-10)
(attach 'e-fz0-e34 's-cx-10)

(attach 'fz0-e41 'cy-00)
(attach 's-fz0-e41 'e-cy-00)
(attach 'e-fz0-e41 's-cy-00)

(attach 'fz0 'ab)
(attach 'fz0-p1 'ab-p1)
(attach 'fz0-p2 'ab-p2)
(attach 'fz0-p3 'ab-p3)
(attach 'fz0-p4 'ab-p4)

(attach 'fz0-e12 'ab-e12)
(attach 's-fz0-e12 's-ab-e12)
(attach 'e-fz0-e12 'e-ab-e12)

(attach 'fz0-e23 'ab-e23)
(attach 's-fz0-e23 's-ab-e23)
(attach 'e-fz0-e23 'e-ab-e23)

(attach 'fz0-e34 'ab-e34)
(attach 's-fz0-e34 's-ab-e34)
(attach 'e-fz0-e34 'e-ab-e34)

(attach 'fz0-e41 'ab-e41)
(attach 's-fz0-e41 's-ab-e41)
(attach 'e-fz0-e41 'e-ab-e41)

; ============================================================
; face fz1
; 顶点: cv-001, cv-101, cv-111, cv-011
; cube 边循环: cx-01+, cy-11+, cx-11-, cy-01-
; 外层目标: ab-
; ============================================================
(cell 'fz1 2 'cube-bdry)
(boundary 'fz1 'gon-fz1)

(cell 'fz1-p1 0 'gon-fz1)
(cell 'fz1-p2 0 'gon-fz1)
(cell 'fz1-p3 0 'gon-fz1)
(cell 'fz1-p4 0 'gon-fz1)

(cell 'fz1-e12 1 'gon-fz1)
(cell 'fz1-e23 1 'gon-fz1)
(cell 'fz1-e34 1 'gon-fz1)
(cell 'fz1-e41 1 'gon-fz1)

(boundary 'fz1-e12 'ends-fz1-e12)
(cell 's-fz1-e12 0 'ends-fz1-e12)
(cell 'e-fz1-e12 0 'ends-fz1-e12)

(boundary 'fz1-e23 'ends-fz1-e23)
(cell 's-fz1-e23 0 'ends-fz1-e23)
(cell 'e-fz1-e23 0 'ends-fz1-e23)

(boundary 'fz1-e34 'ends-fz1-e34)
(cell 's-fz1-e34 0 'ends-fz1-e34)
(cell 'e-fz1-e34 0 'ends-fz1-e34)

(boundary 'fz1-e41 'ends-fz1-e41)
(cell 's-fz1-e41 0 'ends-fz1-e41)
(cell 'e-fz1-e41 0 'ends-fz1-e41)

(attach 's-fz1-e12 'fz1-p1)
(attach 'e-fz1-e12 'fz1-p2)
(attach 's-fz1-e23 'fz1-p2)
(attach 'e-fz1-e23 'fz1-p3)
(attach 's-fz1-e34 'fz1-p3)
(attach 'e-fz1-e34 'fz1-p4)
(attach 's-fz1-e41 'fz1-p4)
(attach 'e-fz1-e41 'fz1-p1)

(attach 'fz1-p1 'cv-001)
(attach 'fz1-p2 'cv-101)
(attach 'fz1-p3 'cv-111)
(attach 'fz1-p4 'cv-011)

(attach 'fz1-e12 'cx-01)
(attach 's-fz1-e12 's-cx-01)
(attach 'e-fz1-e12 'e-cx-01)

(attach 'fz1-e23 'cy-11)
(attach 's-fz1-e23 's-cy-11)
(attach 'e-fz1-e23 'e-cy-11)

(attach 'fz1-e34 'cx-11)
(attach 's-fz1-e34 'e-cx-11)
(attach 'e-fz1-e34 's-cx-11)

(attach 'fz1-e41 'cy-01)
(attach 's-fz1-e41 'e-cy-01)
(attach 'e-fz1-e41 's-cy-01)

(attach 'fz1 'ab)
(attach 'fz1-p1 'ab-p1)
(attach 'fz1-p2 'ab-p4)
(attach 'fz1-p3 'ab-p3)
(attach 'fz1-p4 'ab-p2)

(attach 'fz1-e12 'ab-e41)
(attach 's-fz1-e12 'e-ab-e41)
(attach 'e-fz1-e12 's-ab-e41)

(attach 'fz1-e23 'ab-e34)
(attach 's-fz1-e23 'e-ab-e34)
(attach 'e-fz1-e23 's-ab-e34)

(attach 'fz1-e34 'ab-e23)
(attach 's-fz1-e34 'e-ab-e23)
(attach 'e-fz1-e34 's-ab-e23)

(attach 'fz1-e41 'ab-e12)
(attach 's-fz1-e41 'e-ab-e12)
(attach 'e-fz1-e41 's-ab-e12)
```

---

这里是否有我们在处理 2-torus 时所遇到的 diagram chasing 现象？也就是为了明确粘贴的方向，一个 作为边界的 cell，必须被 attach 多层？

---

有，而且 3-torus 里的 diagram chasing 比 2-torus 更明显：**2-torus 里是 2 层 attach，到了 3-torus 变成 3 层 attach**。这正是递归 boundary 结构在高维的直接推广。

## 1. 直接看一个具体 cell：`s-fx0-e12`

`fx0` 是 `abc` 的 cube 边界中的一个面，它有自己的 4-gon `gon-fx0`；`fx0-e12` 是 4-gon 的一条边，有自己的 boundary complex `ends-fx0-e12`，其中 `s-fx0-e12` 是起点槽位。

它被 attach 到 **三个不同层级的 0-cell**：

```meta-lisp
; 第 1 层：面自己的 4-gon 内部
(attach 's-fx0-e12 'fx0-p1)

; 第 2 层：3-cell 的 cube 边界内部
(attach 's-fx0-e12 's-cy-00)

; 第 3 层：外层 T3 的 2-cell bc 的 boundary
(attach 's-fx0-e12 's-bc-e12)
```

- **第 1 层** `fx0-p1`：确定 `fx0-e12` 在 4-gon 里的起点是哪个 4-gon 顶点。
- **第 2 层** `s-cy-00`：确定这个面边在 cube 边界（3-cell 的 boundary complex）里接的是哪条 cube 边 `cy-00` 的起点。
- **第 3 层** `s-bc-e12`：确定这个面边在 `fx0 → bc` 的外部 attach 中，对应 `bc` 的 4-gon 边 `bc-e12` 的起点。

这三层分别属于：

```text
gon-fx0  （2-cell fx0 的边界坐标系）
   ↑
cube-bdry（3-cell abc 的边界坐标系）
   ↑
gon-bc    （外层 2-cell bc 的边界坐标系）
```

## 2. 端点和方向怎么被钉死

对 `s-fx0-e12` 而言，到外层 `v` 有四条路径：

```meta-lisp
; 路径 1：经 4-gon 顶点 → cube 顶点
s-fx0-e12 -> fx0-p1 -> cv-000 -> v

; 路径 2：经 4-gon 顶点 → bc 顶点
s-fx0-e12 -> fx0-p1 -> bc-p1 -> v

; 路径 3：经 cube 边端点 → cube 顶点
s-fx0-e12 -> s-cy-00 -> cv-000 -> v

; 路径 4：经 bc 边端点 → bc 顶点
s-fx0-e12 -> s-bc-e12 -> bc-p1 -> v
```

四条路径全部汇合到 `v`。这就是高维 diagram chasing：不同层级的 boundary 粘合必须交换，否则同一个 `s-fx0-e12` 会落到两个不同的外层 0-cell，attach map 不一致。

终点 `e-fx0-e12` 同理：

```meta-lisp
e-fx0-e12 -> fx0-p2 -> cv-010 -> v
e-fx0-e12 -> fx0-p2 -> bc-p2 -> v
e-fx0-e12 -> e-cy-00 -> cv-010 -> v
e-fx0-e12 -> e-bc-e12 -> bc-p2 -> v
```

## 3. 反向粘贴怎么体现

看 `fx0-e34`，它在 cube 边循环中是 `cy-01` 的反向：

```meta-lisp
(attach 'fx0-e34 'cy-01)
(attach 's-fx0-e34 'e-cy-01)   ; 起点对终点
(attach 'e-fx0-e34 's-cy-01)   ; 终点对起点
```

这里没有 sign，方向完全靠 `start/end` 交叉表达：

```text
s-fx0-e34  <->  e-cy-01  <->  cv-011
e-fx0-e34  <->  s-cy-01  <->  cv-001
```

同时它到外层 `bc` 也做同样交叉：

```meta-lisp
(attach 'fx0-e34 'bc-e34)
(attach 's-fx0-e34 'e-bc-e34)
(attach 'e-fx0-e34 's-bc-e34)
```

于是两条路径仍然汇合到对应顶点：

```text
s-fx0-e34 -> fx0-p3 -> cv-011 -> v
s-fx0-e34 -> e-cy-01 -> cv-011 -> v
s-fx0-e34 -> e-bc-e34 -> bc-p3 -> v
```

## 4. 一般规律

在 2-torus 里：

- 2-cell 的 1-cell 边界槽位被 attach **2 层**：4-gon 内部顶点 + 外层 1-cell 端点。

在 3-torus 里：

- 3-cell 的 2-cell 面的 1-cell 边界槽位被 attach **3 层**：面自己的 4-gon + cube 边界骨架 + 外层 2-cell 边界。
- 3-cell 的 cube 顶点被 attach 到 `v`，面顶点同时 attach 到 cube 顶点和外层 2-cell 顶点。

一般地，**一个 \(n\)-cell 的边界链经过多少层坐标系，它的 boundary cell 就需要多少层 `attach`**：

```text
外层 complex
  ← n-cell 的 boundary complex (n-1 维)
    ← 其中每个 (n-1)-cell 的 boundary complex
      ← ...
        ← 0-cell
```

每一层都要把子 boundary cell 粘到当前层骨架的对应槽位，同时还要把当前层映射到外层目标。所以一个位于最底层 boundary complex 的 0-cell 槽位，可能累积 \(n\) 层 `attach`（或至少贯穿每层映射）。

## 5. 这是不是冗余

不是冗余，是**分层的方向信息**：

- 缺第 1 层，面的 4-gon 内部边不闭合；
- 缺第 2 层，面在 3-cell 边界球面里找不到对应边，cube 的 2-骨架不成立；
- 缺第 3 层，面到外层 `bc` 的映射方向无法确定。

每层解决一个坐标系里的定位问题；diagram chasing 保证这些定位互相兼容。2-torus 只是 3-torus 规则在 \(n=2\) 时的退化：只有 2 层，所以看起来简单。高维不是引入了新机制，只是把同一套“多层 boundary + 多层 attach + 路径汇合”重复了更多次。
