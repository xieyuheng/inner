# 不需要逆元：反向由“共享端点变量”自动表达

你说得对。`(- toro)` 只是“同一条边反向使用”的简写；在 `glue` 里，只要**每条边都按自己的端点顺序写**，反向使用会通过“环中相邻边共享端点”自动体现：

```meta-lisp
(glue (x y z w)
  (toro x y)
  (polo y z)
  (toro w z)
  (polo x w))
```

这里 `toro` 两次都写成正向 `(toro 起点 终点)`：`(toro x y)` 和 `(toro w z)`。绕环走时：

- 从 `x` 到 `y`：沿 `toro` 正向；
- 从 `y` 到 `z`：沿 `polo` 正向；
- 从 `z` 到 `w`：`toro` 的端点是 `w→z`，所以是**反向**；
- 从 `w` 到 `x`：`polo` 的端点是 `x→w`，所以是**反向**。

**反向不是语法标记，是“绕行方向与端点变量顺序相反”这件事本身。** 因此 `glue` 代数完全可以不用逆元。

下面用递归 `glue` 完整写 3-torus。

---

## 1. 递归 `glue` 语法约定

```meta-lisp
(glue (vars...)
  term...)
```

- `vars` 是本层 glue 绑定的端点变量；
- `term` 可以是：
  - `(cell-name arg...)`：低维 cell 项，`arg` 是它的边界元素（1-cell 的 arg 是两个端点变量；2-cell 的 arg 是它的边界 `glue`）；
  - `(label subterm)`：给子项加外层映射标签，如 `bc+`、`ac-`；
- **相同变量名 = 同一个边界元素**，这就是端口匹配；
- **不使用任何 `(- ...)`**。每条 cell 都按自己的端点顺序正向写；反向由环中共享端点的顺序体现。

---

## 2. 外层 complex 与 0/1/2/3-cell

```meta-lisp
(complex 'T3)

(cell 'v 0 'T3)

(cell 'a 1 'T3)
(cell 'b 1 'T3)
(cell 'c 1 'T3)

(cell 'ab 2 'T3)
(cell 'ac 2 'T3)
(cell 'bc 2 'T3)

(cell 'abc 3 'T3)
```

三个 1-cell 的边界仍是两个 0-cell（不是 glue 环，1 维边界不需要 glue）：

```meta-lisp
(boundary 'a 'ends-a)
(cell 's-a 0 'ends-a)
(cell 'e-a 0 'ends-a)
(attach 's-a 'v)
(attach 'e-a 'v)

(boundary 'b 'ends-b)
(cell 's-b 0 'ends-b)
(cell 'e-b 0 'ends-b)
(attach 's-b 'v)
(attach 'e-b 'v)

(boundary 'c 'ends-c)
(cell 's-c 0 'ends-c)
(cell 'e-c 0 'ends-c)
(attach 's-c 'v)
(attach 'e-c 'v)
```

---

## 3. 三个 2-cell 的边界：用 `glue` 写 4-gon，不用逆元

`ab` 的边界循环是 `a, b, -a, -b`：

```meta-lisp
(boundary 'ab
  (glue (x y z w)
    (a x y)
    (b y z)
    (a w z)     ; a 反向使用：绕行 z→w，但 a 正向是 w→z
    (b x w)))   ; b 反向使用：绕行 w→x，但 b 正向是 x→w
```

`ac` 的边界循环是 `a, c, -a, -c`：

```meta-lisp
(boundary 'ac
  (glue (x y z w)
    (a x y)
    (c y z)
    (a w z)
    (c x w)))
```

`bc` 的边界循环是 `b, c, -b, -c`：

```meta-lisp
(boundary 'bc
  (glue (x y z w)
    (b x y)
    (c y z)
    (b w z)
    (c x w)))
```

这里每个 `glue` 的四个 term 共享端点变量 `x,y,z,w`，形成闭合 1-sphere；`a`/`b`/`c` 的第二次出现是反向，但没有写任何负号。

---

## 4. 3-cell `abc` 的边界：cube 2-sphere 的递归 `glue`

cube 的 8 个顶点变量：

```meta-lisp
v000 v001 v010 v011 v100 v101 v110 v111
```

12 条 cube 边界 1-cell 变量，每条按自己的端点顺序写：

```meta-lisp
X00: v000→v100    X01: v001→v101
X10: v010→v110    X11: v011→v111

Y00: v000→v010    Y01: v001→v011
Y10: v100→v110    Y11: v101→v111

Z00: v000→v001    Z01: v010→v011
Z10: v100→v101    Z11: v110→v111
```

六个面各是一个 2-cell 项，其边界用子 `glue` 写 4-gon；面标签给出它映射到外层哪个 2-cell 及方向：

```meta-lisp
(boundary 'abc
  (glue (v000 v001 v010 v011 v100 v101 v110 v111)

    ; fx0 → bc+
    (bc+
      (glue ()
        (Y00 v000 v010)
        (Z01 v010 v011)
        (Y01 v001 v011)   ; 绕行 v011→v001，反向
        (Z00 v000 v001))) ; 绕行 v001→v000，反向

    ; fx1 → bc-
    (bc-
      (glue ()
        (Y10 v100 v110)
        (Z11 v110 v111)
        (Y11 v101 v111)   ; 反向
        (Z10 v100 v101))) ; 反向

    ; fy0 → ac+
    (ac+
      (glue ()
        (X00 v000 v100)
        (Z10 v100 v101)
        (X01 v001 v101)   ; 反向
        (Z00 v000 v001))) ; 反向

    ; fy1 → ac-
    (ac-
      (glue ()
        (X10 v010 v110)
        (Z11 v110 v111)
        (X11 v011 v111)   ; 反向
        (Z01 v010 v011))) ; 反向

    ; fz0 → ab+
    (ab+
      (glue ()
        (X00 v000 v100)
        (Y10 v100 v110)
        (X10 v010 v110)   ; 反向
        (Y00 v000 v010))) ; 反向

    ; fz1 → ab-
    (ab-
      (glue ()
        (X01 v001 v101)
        (Y11 v101 v111)
        (X11 v011 v111)   ; 反向
        (Y01 v001 v011))) ; 反向
  ))
```

**没有逆元。** 每条 cube 边（如 `Y00`）在多个面中都写成 `(Y00 v000 v010)`；反向由它在某个面 4-gon 中“绕行方向与端点顺序相反”体现。共享端点变量 `v...` 强制所有面在顶点层一致。

---

## 5. 还需要补的两层映射

上面的 `glue` 已经确定了：

- 6 个面 → 外层 `bc/ac/ab` 及方向（面标签）；
- 12 条 cube 边 → 8 个 cube 顶点（边项中的端点变量）；
- 每个面的 4-gon 边界环及绕行方向（子 glue 的项顺序 + 共享端点）。

但还差两类到**外层 T3** 的映射：

```meta-lisp
; cube 边 → 外层 1-cell
(X00 -> a) (X01 -> a) (X10 -> a) (X11 -> a)
(Y00 -> b) (Y01 -> b) (Y10 -> b) (Y11 -> b)
(Z00 -> c) (Z01 -> c) (Z10 -> c) (Z11 -> c)

; cube 顶点 → 外层 0-cell
(v000 -> v) ... (v111 -> v)
```

这两类映射可以写成标签或 `attach`，它们不是 `glue` 内部“环/球面”的结构，而是这个边界 complex 到外层骨架的映射。把它们补上后，整个 3-torus 的 attach map 就完整了。

---

## 6. 为什么不逆元也够，以及 diagram chasing 去哪了

- **反向**：`(toro x y)` 和 `(toro w z)` 都是正向写；环中从 `z` 到 `w` 时，因为共享端点把 `toro` 的另一端放在前面，绕行自动反向。不需要 `(- ...)`。
- **diagram chasing**：现在由**变量共享**强制。例如 `Y00` 在 `bc+` 和 `ab+` 中都写成 `(Y00 v000 v010)`，所以它在两个面里的端点相同；绕 `ab+` 时从 `v010` 到 `v000`，正好是反向。所有这样的共享边一致性检查，就是之前手工 `attach` 的 diagram chasing；在 `glue` 语法里，它是**同一变量名出现多次必须绑定同一实体**这一条规则。

**结论**：不用逆元完全可以。递归 `glue` 在每个维度上都是“列出边界项，共享端点变量”，方向由绕行顺序自动决定；3-torus 的 cube 边界可以完整写成上面的六个面 + 子 glue 的形式。只要再补上“cube 边→外层 a/b/c”和“cube 顶点→v”两层映射，信息就充分，不再有歧义。

