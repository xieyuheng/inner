---
title: intro
---

# TODO

```meta-lisp
(define-complex torus
  (define origin (make-cell 0))
  (define toro (make-cell 1))
  (define polo (make-cell 1))
  (attach-endpoints toro
    (start origin)
    (end origin))
  (attach-endpoints polo
    (start origin)
    (end origin))
  (define spoke (make-cell 2))
  (attach-polygon spoke
    toro polo (- toro) (- polo)))
```

# prolog

```prolog
complex(Id, Dim).            % 一个 complex 实体
cell(Id, Dim, Owner).        % 一个 cell 实体：属于哪个 complex

boundary(Cell, BComplex).    % 引入 cell 时同时产生的坐标 complex
attach(BdryCell, OuterCell). % 后续粘贴：B 中的 cell → 外部 cell
```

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
(boundary 'spoke '4-gon)
(cell 'point-1 0 '4-gon)
(cell 'point-2 0 '4-gon)
(cell 'point-3 0 '4-gon)
(cell 'point-4 0 '4-gon)
(cell 'edge-1-2 1 '4-gon)
(cell 'edge-2-3 1 '4-gon)
(cell 'edge-3-4 1 '4-gon)
(cell 'edge-4-1 1 '4-gon)
(boundary 'edge-1-2 'endpoints-3)
(cell 'start-3 0 'endpoints-3)
(cell 'end-3 0 'endpoints-3)
(attach 'start-3 'point-1)
(attach 'end-3 'point-2)
(boundary 'edge-2-3 'endpoints-4)
(cell 'start-4 0 'endpoints-4)
(cell 'end-4 0 'endpoints-4)
(attach 'start-4 'point-2)
(attach 'end-4 'point-3)
(boundary 'edge-3-4 'endpoints-5)
(cell 'start-5 0 'endpoints-5)
(cell 'end-5 0 'endpoints-5)
(attach 'start-5 'point-3)
(attach 'end-5 'point-4)
(boundary 'edge-4-1 'endpoints-6)
(cell 'start-6 0 'endpoints-6)
(cell 'end-6 0 'endpoints-6)
(attach 'start-6 'point-4)
(attach 'end-6 'point-1)

(attach 'point-1 'origin)
(attach 'point-2 'origin)
(attach 'point-3 'origin)
(attach 'point-4 'origin)

(attach 'edge-1-2 'toro)
(attach 'start-3 'start-1)
(attach 'end-3 'end-1)

(attach 'edge-2-3 'polo)
(attach 'start-4 'start-2)
(attach 'end-4 'end-2)

(attach 'edge-3-4 'toro)
(attach 'start-5 'end-1)
(attach 'end-5 'start-1)

(attach 'edge-4-1 'polo)
(attach 'start-6 'end-2)
(attach 'end-6 'start-2)
```

# TODO

我在像如何用语法设计的技巧，
来简化对边界中的 cell 的大量 attach。

我在设想一种 cell complex 之中的代数，
代数的生成元是 cell，代数的元素是 cell 的 glue。

比如：

```meta-lisp
(glue (x v)
  (R x z)
  (S z v))

(glue (x y w)
  (R x y z)
  (S z w))
```

可否先用这种高维代数中的乘法，
也就是 `glue` 构造出多边形，
比如 `toro polo (- toro) (- polo)`，
就可以表示为：

```meta-lisp
(glue ()
  (toro x y)
  (polo y z)
  (toro w z)
  (polo x w))
```

然后再考虑，就这种多边形引入 2-cell？

问题是，2-cell 的边界是 1-sphere，
只要 glue 合法，并且 glue 之后元素没有边界，
就可以判定 glue 的结果是 1-sphere。

然而 3-cell 的边界是 2-sphere，
用这种代数在 2-cell 之间 glue，
构造出来没有边界的元素之后，
也不能保证是 2-sphere。

这样这个方法是否就行不通？
或者说，没有边界的 glue 出来的元素是否是 2-sphere？
