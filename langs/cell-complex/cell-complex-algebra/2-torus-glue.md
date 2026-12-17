沿用你之前的命名（`torus`、`origin`、`toro`、`polo`、`spoke`、`4-gon`、`point-1..4`、`edge-1-2..4-1`、`endpoints-3..6`、`start-3..6`/`end-3..6`），用 `glue` 写出来是这样。

## 1. 用 `glue` 写 2-torus

```meta-lisp
(complex 'torus)

(cell 'origin 0 'torus)

(cell 'toro 1 'torus)
(boundary 'toro 'endpoints-1)
(cell 'start-1 0 'endpoints-1)
(cell 'end-1 0 'endpoints-1)
(attach 'start-1 'origin)
(attach 'end-1 'origin)

(cell 'polo 1 'torus)
(boundary 'polo 'endpoints-2)
(cell 'start-2 0 'endpoints-2)
(cell 'end-2 0 'endpoints-2)
(attach 'start-2 'origin)
(attach 'end-2 'origin)

(cell 'spoke 2 'torus)

; 4-gon 的边界用 glue 写出，边名沿用原命名
(glue '4-gon (point-1 point-2 point-3 point-4)
  (edge-1-2 (toro point-1 point-2))
  (edge-2-3 (polo point-2 point-3))
  (edge-3-4 (toro point-4 point-3))
  (edge-4-1 (polo point-1 point-4)))
```

`glue` 的四项对应环上 `point-1 → point-2 → point-3 → point-4 → point-1`：

- `edge-1-2`：`toro` 正向 `point-1 → point-2`；
- `edge-2-3`：`polo` 正向 `point-2 → point-3`；
- `edge-3-4`：`toro` 正向 `point-4 → point-3`，所以环上从 `point-3` 走到 `point-4` 时是**反向使用**；
- `edge-4-1`：`polo` 正向 `point-1 → point-4`，环上从 `point-4` 走到 `point-1` 时**反向使用**。

没有 `(- ...)`，反向由端点变量的顺序自动决定。

## 2. 它展开后的完整数据（与之前的命名一致）

```meta-lisp
(boundary 'spoke '4-gon)

(cell 'point-1 0 '4-gon)
(cell 'point-2 0 '4-gon)
(cell 'point-3 0 '4-gon)
(cell 'point-4 0 '4-gon)

(cell 'edge-1-2 1 '4-gon)
(cell 'edge-2-3 1 '4-gon)
(cell 'edge-3-4 1 '4-gon)
(cell 'edge-4-1 1 '4-gon)

; edge-1-2：toro 正向 point-1 -> point-2
(boundary 'edge-1-2 'endpoints-3)
(cell 'start-3 0 'endpoints-3)
(cell 'end-3 0 'endpoints-3)
(attach 'start-3 'point-1)
(attach 'end-3 'point-2)
(attach 'edge-1-2 'toro)
(attach 'start-3 'start-1)
(attach 'end-3 'end-1)

; edge-2-3：polo 正向 point-2 -> point-3
(boundary 'edge-2-3 'endpoints-4)
(cell 'start-4 0 'endpoints-4)
(cell 'end-4 0 'endpoints-4)
(attach 'start-4 'point-2)
(attach 'end-4 'point-3)
(attach 'edge-2-3 'polo)
(attach 'start-4 'start-2)
(attach 'end-4 'end-2)

; edge-3-4：环上 point-3 -> point-4，但 toro 正向是 point-4 -> point-3，所以反向
(boundary 'edge-3-4 'endpoints-5)
(cell 'start-5 0 'endpoints-5)
(cell 'end-5 0 'endpoints-5)
(attach 'start-5 'point-3)
(attach 'end-5 'point-4)
(attach 'edge-3-4 'toro)
(attach 'start-5 'end-1)
(attach 'end-5 'start-1)

; edge-4-1：环上 point-4 -> point-1，但 polo 正向是 point-1 -> point-4，所以反向
(boundary 'edge-4-1 'endpoints-6)
(cell 'start-6 0 'endpoints-6)
(cell 'end-6 0 'endpoints-6)
(attach 'start-6 'point-4)
(attach 'end-6 'point-1)
(attach 'edge-4-1 'polo)
(attach 'start-6 'end-2)
(attach 'end-6 'start-2)

; 4-gon 顶点 → origin
(attach 'point-1 'origin)
(attach 'point-2 'origin)
(attach 'point-3 'origin)
(attach 'point-4 'origin)
```

## 3. 效果

`glue` 这一行：

```meta-lisp
(glue '4-gon (point-1 point-2 point-3 point-4)
  (edge-1-2 (toro point-1 point-2))
  (edge-2-3 (polo point-2 point-3))
  (edge-3-4 (toro point-4 point-3))
  (edge-4-1 (polo point-1 point-4)))
```

等价于上面整段展开数据：

- 自动生成 `4-gon` 的 `point-1..4` 和 `edge-1-2..4-1`；
- 每条 `edge` 自动生成 `endpoints-3..6`、`start-3..6`、`end-3..6`；
- `start-k/end-k` 自动 attach 到相邻的 `point-i/point-j`（内部）；
- `edge-i-j` 自动 attach 到 `toro`/`polo`，`start-k/end-k` 自动 attach 到 `start-1/end-1` 或 `start-2/end-2`（外部）；
- 反向由 `(toro point-4 point-3)`、`(polo point-1 point-4)` 这种端点顺序自动产生，无需负号。

最后的 `point-1..4 → origin` 仍是显式 attach：`glue` 只管边界内部的环和它到外层 1-cell 的方向，0-cell 到外层 0-cell 的塌缩是单独一层。
