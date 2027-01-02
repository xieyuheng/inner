---
title: The Little Learner
website: "https://www.thelittlelearner.com"
---

# Foreword by Guy L. Steele Jr.

> This book is _exactly_ right.

> Dan Friedman, with his able and expert co-authors, has
> been writing books in his unique “Little” style for over
> four decades. Every one is a gem, explaining deep and
> important ideas in computer science in bite-sized chunks.
> Dan and his co-authors have raised the “programmed
> learning” question-and-answer format to an art form, to a
> conversational style that seems almost breezy.  This very
> volume introduces two innovations, _nuggets_ and _revision
> charts_, that further streamline the presentation of
> chunks of program code and their behavior.

nuggets 就是代码块。

> The authors themselves remark: “Little” books are all
> about packaging ideas neatly into little boxes.

可否让 AI agent 为某个领域的知识生成 little books？

# Preface

> Deep learning, an emerging area of artificial
> intelligence, has revolutionized the way problems are
> solved, be it winning at Go, recognizing cats in pictures,
> or asking a smart speaker to order pizza. The most
> beautiful thing about deep learning is how simple pieces
> come together to solve large, complex problems. How can we
> understand what makes these deep learning tools work? Our
> approach is to build them, a little bit at a time, and
> watch them work.

> This book builds up a collection of concepts, with nearly
> all of them being functions.

因此「文学式编程」也应该以用函数表达的概念为元素，
而不是以任意的代码片段为元素。

> We also categorize key properties as either _rules_ or
> _laws_. Our rules are about the structure of entities,
> like their sizes. Our laws, on the other hand, are about
> the behavior of entities, like their equalities and
> invariants.

structure knowledge and behavior knowledge of entities。

# 0: Are You Schemish?

复习一下 Scheme。

# 1: The Lines Sleep Tonight

介绍 line 这个简单的函数。

```
y = w x + b
```

```scheme
(define line
  (lambda (x)
    (lambda (w b)
      (+ (* w x) b))))
```

> Here, though, we deal with a different kind of problem,
> where `x` is known, but `w` and `b` must be figured out
> from a bunch of given values of `x` and `y`.

从这个反向的参数顺序，
已经可以看到机器学习的特点了。

形式参数的分类：

- w，b -- parameters
- x -- argument

翻译建议：

- w, b 是「模型参数」，或「可学习参数」
- x 是「自变量」，或「输入数据」

> Functions that accept parameters after the arguments are
> known as
>
>   parameterized functions
>
> Parameterized functions are used where we must figure out
> the right values for the parameters (here, `w` and `b`)
> from given values of `x` and the corresponding values of `y`.

已知「带参数的函数」（parameterized functions）
和输入输出的「数据集」（data set），
就可以推测出合理的模型参数（parameters）。

带参数的函数：

```
y = w x + b
```

数据集：

```scheme
(define line-xs [2.0 1.0 4.0 3.0])
(define line-ys [1.8 1.2 4.2 3.3])
```

找到最合适的模型参数为 `w = 1` 与 `b = 0`：

- 具体的寻找方式，我们先不讨论。

```
y = x
```

这就是「从数据集学习模型参数」的一个具体例子。

习得模型参数之后，
对于新输入我们就可以预测其输出。

比如对于 `x = 3.79` 预测 `y = 3.79`。

> We refer to this as the _predicted_ `y` for a given `x`.

一句话定义 learning：

> Finding the parameters of a function from a data set
> is known as _learning_.

在这本书中，
结构相关的知识称作 rule，
行文相关的知识称作 law。

这里给出第一条 rule：

> **The Rule of Parameters**
>    (Initial Version)
>
> Every parameter is a number.

> The parameters `w` and `b` here are collectively known as
> the parameter set, which we refer to as `θ`.
>
> So, our `θ` has two parameters. They are referred to as
> members of `θ`.

```scheme
(define line
  (lambda (x)
    (lambda (θ)
      (+ (* (ref θ 0) x) (ref θ 1)))))
```

> Can we define a function that determines `θ` for any data
> set?  Yes, we can, and such a function is an example of
> what is known as _machine learning_.

# 2: The More We Learn, the Tenser We Become

介绍 Tensor 的概念。

所有的实数称为标量（scalar）。

以标量为元素的是 tensor-1：

> [5.0 7.18 π]

- 类似向量和一维数组，但是不允许为空。

以 tensor-1 为元素的是 tensor-2：

> [[7 6 2 5] [3 8 6 9] [9 4 8 5]]

一般的，以 tensor-m 为元素的是 tensor-m+1，
但是有一个条件：所有 tensor-m 的长度必须相等。

tensor 的这个属性叫做 rank。

> The _rank_ of a tensor tells us how deeply nested its
> elements are.

> **The Rule of Rank**
>
> A tensor's rank is the number of left square brackets
> before its leftmost scalar.

如果是在 meta-lisp 中，
可能会有如下函数命名：

```meta-lisp
tensor-length
tensor-get
tensor-shape
tensor-rank
```

作为 tensor-m+1 元素的所有 tensor-m 的长度必须相等。
这个限制可以用来定义 tensor 的 shape。

比如 `[[5.2 6.3 8.0] [6.9 7.1 0.5]]`
的 shape 是 `(list 2 3)`，
因为这个 tensor-2 有 2 个 tensor-1 元素，
每个 tensor-1 有 3 个 tensor-0 元素。

又比如 `[[[5] [6] [8]] [[7] [9] [5]]]`
的 shape 是 `(list 2 3 1)`，
因为这个 tensor-3 有 2 个 tensor-2 元素，
每个 tensor-2 有 3 个 tensor-1 元素，
每个 tensor-1 有 1 个 tensor-0 元素。

scalar 的 shape 是空列表 `(list)`。

一个用来在术语上区分 list 和 tensor 的 rule：

> **The Rule of Members and Elements**
>
> Non-empty lists have members
> and non-scalar tensors have elements.

> **The Rule of Uniform Shape**
>
> All elements of a tensor must have the same shape.

> **The Law of Rank and Shape**
>
> The rank of a tensor is equal to the length of its shape.

```scheme
(define rank
  (λ (t)
    (ranked t 0)))

(define ranked
  (λ (t a)
    (cond
     ((scalar? t) a)
     (else (ranked (tref t 0) (add1 a))))))
```

> **The Law of Simple Accumulator Passing**
>
> In a simple accumulator passing function definition
> every recursive function invocation is unwrapped,
> and the definition has
> - at most one argument that _does not change_;
> - an argument that _changes towards a true_ base test;
> - andanother that _accumulates_ a result.

> Every Scheme system is required to support _tail call
> optimization_ which makes each unwrapped recursive
> invocation behave the same as a loop.

# Interlude I: The More We Extend, the Less Tensor We Get

将标量的函数，
逐点扩展（pointwise extension）成张量函数。

进一步，对于二元函数，
只要一个 tensor 的 shape
是另一个 tensor 的 shape 的后缀，
扩张就都成立。

比如：

- `(list 3)`
- `(list 2 3)`

```scheme
(+ [6 9 1] [[4 3 8] [7 4 7]])
;; =>
[(+ [6 9 1] [4 3 8])
 (+ [6 9 1] [7 4 7])]
```

接受 tenser-1 参数的 `sum-1`，
也可以被扩展为接受 tenser-1+n 参数的 `sum`。
`sum` 会消除 shape 的最后一个元素，
比如 `(list 1 2 3)` 会变为 `(list 1 2)`。

> **The Law of Sum**
>
> For a tensor `t` with rank `r > 0`,
> the rank of `(sum t)` is `r − 1`.

> If we use extended functions to form new functions, then
> the new functions also automatically work in an extended
> fashion.

这里的例子是 `line`。

- 注意，argument 是 tensor；
  parameters 是 list。

```scheme
((line [2 7 5 11]) (list 4 6))
```

> This interlude is about how it is possible to extend
> functions that operate on fixed ranks of tensors into
> functions that also accept tensors of different ranks. We
> use the concept of _descending_ into the higher-ranked
> tensors to accomplish this.

这个扩张将会在之后用来实现「自动微分」，
但是实际的高效的自动微分计算，
是不能使用这种动态语言的方式的，
甚至可能也不能使用这里对于不同 shape 的 tensor 的重载。

问题：静态类型语言应该如何处理未来的自动微分问题？

# 3: Running Down a Slippery Slope

介绍最小二乘法与梯度。

> Let us now return to defining a function to automatically
> find the `θ` that best fits (from frame 27:29) the given
> data set in 24:17. We refer to this `θ` as _well fitted_.

learning 问题是根据数据集寻找模型参数，
机器学习的方法，首先要把这个问题转化为一个「求极值点」问题。
所谓「求极值点」，就是求使得目标函数取极值的模型参数。

> 数据集 + 模型 -> 目标函数

类型如下的「模型函数」：

```meta-lisp
(-> input-data-t parameters-t
    output-data-t)
```

需要被转化为等待数据集的函数：

```meta-lisp
(-> input-data-t output-data-t parameters-t
    real-t)
```

而其中 `input-data-t + output-data-t = data-set-t`，
并且 data set 是已知的，所以就得到「目标函数」：

```meta-lisp
(-> parameters-t real-t)
```

当模型参数为 well fitted 时，目标函数取极值。

> Here we introduce
>
>   successive approximations
>
> a way to find a well-fitted `θ`.

> We determine `θ[0]` and `θ[1]` by arbitrarily starting them
> at `0.0`. We then repeatedly revise `θ` to bring it as
> close as we wish to what it must finally be.

我们需要一个任意的起始 `θ`，
然后找到一个度量模型与数据拟合（fit）程度的方式，
度量的结果称为 loss，然后求解一个 loss 的极值点问题。

> In order to do that, we need to know how far away we are
> from the well-fitted `θ`.
>
> We need a _single_ scalar that tells us how close or how
> far away we are. This scalar is known as the _loss_. The
> well-fitted `θ` would be the one where this loss is as
> close to `0.0` as possible.
>
> When the loss is `0.0`, it is _ideal_.

> We determine this scalar, or loss, every time we revise
> `θ`. Since the loss shows us how far away we are from the
> well-fitted `θ`, we use it as a guide for revising `θ`.

```scheme dashed
(define l2-loss
  (lambda (xs ys)
    (lambda (θ)
      (let ((predicted-ys ((line xs) θ)))
        (sum
         (square
          (sub ys predicted-ys)))))))
```

> In mathematics, the square root of the sum of the squares
> of a tensor-1 is known as L2-norm. The L2-norm is also
> known as Euclidean distance.

我们这里没有 square root，
所以用的是 Euclidean distance 的平方。

> When used as a loss function, however, the square root is
> typically left out. Another variant of this loss function
> divides the sum of the squares by the number of elements
> in the tensor to produce a mean squared error (or MSE)
> loss function.

把对 `line` 定义的 `l2-loss` 一般化：

```scheme solid
(define l2-loss
  (lambda (target)
    (lambda (xs ys)
      (lambda (θ)
        (let ((predicted-ys ((target xs) θ)))
          (sum
           (square
            (sub ys predicted-ys))))))))
```

在带有 auto-currying 的语言中，可以直接写：

```meta-lisp
(define (l2-loss target xs ys θ)
  (let ((predicted-ys ((target xs) θ)))
    (sum (square (sub ys predicted-ys)))))
```

`(l2-loss target)` 称作「待参函数」（expectant function）。

> ... because it is _expecting_ a data set as arguments.

`(l2-loss target xs ys)` 称作「目标函数」（objective function）。

> When provided with a `θ`, the objective function produces
> a scalar representing the loss, which is a measure of how
> far away we are from the well-fitted `θ`.

也就是优化问题中的目标函数。
我们要找到目标函数的最优参数，
使得其函数值（这里的 loss）最小。

下面就要用「逐步逼近法」（successive approximations）
来寻找最优参数，这就需要求出「逐步逼近」的方向，
这就需要「梯度」。

> We have to be wary that our revision of `θ[0]` always
> moves us closer to, but does not overshoot, the ideal
> loss.

> We take a small scalar (like `0.01`), and multiply the
> rate of change by it, and revise `θ[0]` by that amount.

> This small scalar is known as the
>
>   learning rate
>
> Since we use this scalar often, we have a special symbol
> for it: `α`

> The learning rate (usually a very small number between
> `0.0` and `0.01`) is also known as the step size. We'll
> see more of how to find an appropriate learning rate in
> later chapters.
>
> The step size is sometimes written as `λ`, but because we
> already have a meaning for `λ`, we prefer to use a
> different Greek letter.

> **The Law of Revision**
>   (Initial Version)
>
> new `θ[0]` = `θ[0]` − (`α` × rate of change of `loss`
> with respect to `θ[0]`)

其中 rate of change of `loss` with respect to `θ[0]`，
就是 `loss` 函数针对第一个参数的偏导数。

这一章用一个小的扰动 0.0099，
来计算偏导数的近似值，
这种方法是「有限差分」（finite difference）。

# 预习：反向模式自动微分

「反向模式自动微分」
（Reverse-Mode Automatic Differentiation）。

```
z = (x + y) * y
```

一条链上嵌套的表达式，可以用嵌套函数的链式法则求偏导数。

为什么一个变量的多次出现，可以通过累加来计算偏导数？

因为微分研究的是「局部线性化」，
而线性系统满足叠加原理。

线性性的直接后果就是叠加：
几个小扰动一起作用，总效应等于各自单独作用之和，
交叉项是二阶小量，可以忽略。

所以当 `y` 在 `f(x, y)` 中出现两次时，
你可以假装「先只让第一个 `y` 变，再只让第二个 `y` 变」：
- 第一个位置贡献一份 `Δz1`
- 第二个位置贡献一份 `Δz2`
总变化：`Δz ≈ Δz1 + Δz2`
除以 `Δy` 取极限，就是梯度相加。

另外一种理解方式是：
把每次出现看作是不同的变量，
然后再嵌套一层恒等函数，
用恒等函数的链式法则。

```
∂z/∂y = ∂z/∂y1 * ∂y1/∂y
      + ∂z/∂y2 * ∂y2/∂y
```

机器学习的框架，就是要把这个反向传播的计算图，
编译到 GPU 的 primitive 操作（GPU kernel）。
其实机器学习所要解决的，就是一个编译与编译器优化问题。

如此看来，我的工作应该是：

- 设计一个基于 lisp 语法的模型描述语言。
- 得到反向传播计算图，并编译到 GPU kernel。
- 从而完成机器学习任务。

# 4: Slip-slidin’ Away

这一章介绍递归下降法。

上一章我们已经把 learning 问题转化为了「求极值点」问题，
并且大致给出了解决「求极值点」问题的思路。

这一章继续完善「求极值点」问题的解法。

对于固定的 `θ[1]` 而言，
横轴是 `θ[0]` 纵轴是 loss，
画图就可以看出这个「求极值点」问题的全貌。

在这个图中某一点的切线的斜率，
就是梯度在这一点的第一个分量。

> The rate of change that we have determined is the
>
>   slope of the tangent
>
> This slope has a different name so we don't confuse it
> with `θ[0]`. It is known as the
>
>   gradient
>
> A gradient is a general way of understanding the rate of
> change of a parameterized function with respect to _all_
> its parameters.

我们将会用自动微分算法实现一个 `gradient` 函数。

```meta-lisp
(define-type parameter-t tensor-t)
(define-type parameters-t (list-t parameter-t))

(claim gradient
  (-> (-> parameters-t scalar-t) parameters-t
      parameters-t))
```

一个没法在类型中表达的不变量是：
在某个 parameters 上的 gradient，
其形状和 parameters 一致。

注意「自动微分」与「符号微分」的区别，
「符号微分」要求给出某个函数的导数的一般表达式，
而「自动微分」只要求能够计算函数在每一点的具体导数。

先实现一个一般的，用来迭代 `f` 多次的辅助函数：

```scheme
(define revise
  (lambda (f revs θ)
    (cond
     ((zero? revs) θ)
     (else
      (revise f (sub1 revs) (f θ))))))
```

> Now let's get back to defining a (revision) function that
> guides us from one `θ` to the next.

在 revision 中：

> We multiply the gradient for a given parameter by the
> learning rate α and subtract it from that parameter.

如何理解这里的「减法」而不是「加法」？
因为导数度量的是增加的速度，
因此梯度指向损失函数上升最快的方向，

- 如果梯度为正：`∂L/∂θ[i] > 0`，
  说明增大 `θ[i]` 会让损失变大，所以应该减小 `θ[i]`。
  减去一个正数，正好让它变小。

- 如果梯度为负：`∂L/∂θ[i] < 0`，
  说明增大 `θ[i]` 会让损失变小，所以应该增大 `θ[i]`。
  减去一个负数，等于加上一个正数，正好让它变大。

所以统一写成「减去梯度」，
就能自动沿着损失下降最快的方向走，
这叫做「梯度下降」。

> **The Law of Revision**
>   (Final Version)
>
> new `θ[i]` = `θ[i]`
>   − (`α` × rate of change of `loss` w.r.t. `θ[0]`)

> This algorithm for finding parameters is known as
>
>   optimization by gradient descent
>
> Who knew sliding down a slippery slope would be this much
> fun!

# Interlude II: Too Many Toys Make Us Hyperactive

介绍 dynamic scope，
可以用来处理递归下降法中的「超参数」（hyperparameters）。

「超参数」的特点是必须就具体情况通过实验来确定。

我们在练习实现的时候可以不用 dynamic scope，
因为这是一个程序语言级别的功能，
而一般的程序语言没有 dynamic scope 这个功能。

在一般的程序语言中，我们可以使用的备选方案是：

- 方案 A：直接多带一个参数 `options`，
  把需要的所有参数都传到函数里。
  缺点是所有函数都会多一个参数。

- 方案 B：用 stack 来模拟 dynamic scope。

> **The Rule of Hyperparameters**
>
> Every hyperparameter either is a scalar or has no value.

```scheme
(declare-hyper smaller)
(declare-hyper larger)

(with-hypers
    ((smaller 1)
     (larger 2000))
  (+ smaller larger))
```

> A `let`-expression creates a new local name for a value,
> but a `with-hypers` provides a new value for a
> pre-existing name that has been declared as a
> hyperparameter.

为了避免大量传递参数，可能还是需要「方案 B」。
只不过我们可以完全用 stack 实现，
让取 hyperparameter 的表达式变得更 explicit。

比如：

- `with-hyper` 和 `hyper-get` 都实为函数。

```scheme
(with-hyper smaller 1
  (lambda ()
    (with-hyper larger 2000
      (lambda ()
        (+ (hyper-get smaller)
           (hyper-get larger))))))
```

看来这样是不合理的，因为语法太啰嗦了，
还是需要专门实现 dynamic scope 的语法。

scheme 标准中，
直接把 dynamic scoped variable 当作零元函数：

```scheme
(define smaller (make-parameter 0))
(define larger (make-parameter 0))

(parameters
    ((smaller 1)
     (larger 2000))
  (+ (smaller) (larger)))
```

早期 scheme 有 `fluid-let`：

```scheme
(fluid-let
    ((smaller 1)
     (larger 2000))
  (+ smaller larger))
```

其实现方式是先用 `set!` 临时改变局部变量，
在结束之后再 `set!` 回之前的值。

这样实现的好处是：

- 不用声明动态作用域变量。
- 不用额外设置 stack。

缺点是不能正确处理 `call/cc`。

scheme 中有一个专门和 `call/cc`
配合使用的函数 `dynamic-wind`，
利用这个函数，可以实现支持 `call/cc` 的
`make-parameter` 和 `parameters`。

# 5: Target Practice

之前用 line 测试了递归下降法，
line 被称为 target，
这章找更多的 target 函数来练习一下。

target 包括：

- 一个非线性函数 -- 二次函数 quad，
- 一个多元函数 -- 平面 plane。

这里再次需要用「溯因推理」的方式，
猜测出这些 target 的模型。

需要介绍线性与非线性函数，
需要介绍二次函数，等等新概念。
方式是给出简要的精准的定义，
然后再次拆解定义中没有定义的概念。
这最终会像一个树状图一样，
把所有概念的定义产开成常识。

```scheme
(nonlinear-function
 "a nonlinear function is not linear in its arguments."
 (linear-function
  "a linear function one that uses only addition
   and scaling to find its result."
  (scaling
   "scaling multiplies its argument
    by a fixed value or by a parameter.")))

(quadratic-data-set
  "it can be predicted by a quadratic function."
  (quadratic-function
   "Here is a general definition of a quadratic function: ..."))
```

```scheme
(define quad
  (lambda (t)
    (lambda (θ)
      (+ (* (ref θ 0) (square t))
         (+ (* (ref θ 1) t)
            (ref θ 2))))))
```

这个概念树的展开过程中，
可以辅助例子和解释。

另外我们可以发现，
某些概念是用大量的例子来引入的，
比如 "The Little Schemer" 的开头，
对原子性概念的定义。

因此我们可以总结：

- 原子型概念，用大量例子与操作来建立直觉。
- 复合型概念，通过精准简洁的定义来展开概念树。

这是自上而下的讲授方法，
也有自下而上的，比如对 learning 的精确定义之前，
先预习了 function 和 parameters 以及 data set 的概念。

与其说是「概念树」，
不如说是由概念的定义所引出的依赖关系所形成的「概念格」，
底层是假设读者已知「基础概念」，
上层是需要学习的「新概念」。

每个章节，其实都是以线性讲述的方式，
在这个「概念格」中探索了一部分。

介绍 plane 的模型：

```scheme
(define plane
  (lambda (t)
    (lambda (θ)
      (+ (dot-product-1-1 (ref θ 0) t)
         (ref θ 1)))))

(define dot-product-1-1
  (lambda (w t)
    (sum-1 (* w t))))
```

此时 `θ[0]` 和 `t` 都是 tensor-1，
从而扩展了 data sets 和 parameters 的例子。

> **The Rule of Data Sets**
>
> In a data set `(xs, ys)` both `xs` and `ys` must have the
> same number of elements.  The elements of `xs`, however,
> can have a different shape from the elements of `ys`.

数据集是 tensor，比如：

- 尽管最外层的 tensor 只是为了表达「数据集」中的「集」。
  由于集合中的数据形状相等，所以满足 tensor 的要求。

```scheme
(define plane-xs
  [[1.0 2.05]
   [1.0 3.0]
   [2.0 2.0]
   [2.0 3.91]
   [3.0 6.13]
   [4.0 8.09]])

(define plane-ys
  [13.99
   15.99
   18.0
   22.4
   30.2
   37.94])
```

> **The Rule of Parameters**
>   (Final Version)
>
> Every parameter is a tensor.

> **The Rule of θ**
>
> `θ` is a list of parameters
> that can have different shapes.

parameters 的具体形状，
要看 parameters 在模型中的具体用法才能确定。
比如在 plane 这个例子中，
可以根据「类型推导」找出 parameters 的形状，
当然这不是真的类型推导，
因为 shape 信息不再类型中。

在没有 dependent type 的情况下，
也许可以直接把带有 shape 的 tensor 类型内置到语言中。

进一步，也许通过给 meta-lisp 加一个 macro system，
就可以让 meta-lisp 成为 machine learning 的 meta language。

# Interlude III: The Shape of Things to Come

tensor-2 是矩阵。

比如下面的矩阵呢 shape 是 `(2 3)`：

```scheme
[[2 4 5]
 [6 7 8]]
```

比如 shape 为 `(3 1)` 的是 column matrix：

```scheme
[[5]
 [7]
 [8]]
```

而 shape 为 `(1 3)` 的是 row matrix：

```scheme
[[5 7 8]]
```

这一节介绍新的 Tensor 的缩写，
并且要标注 shape 来区分 row vector -- 比如 shape 为 `(3)`，
与 row matrix -- 比如 shape 为 `(1 3)`。

# 笔记：函数类型总结

解释写在代码块之后。

```meta-lisp
(define-type parameters-t (list-t tensor-t))

(define-type target-fn-t
  (-> tensor-t parameters-t tensor-t))
```

`target-fn-t`
也可以称为「模型函数」，从输入预测输出。
- 第一个参数是「输入数据」；
- 第二个参数是「模型参数」或「模型权重」；
- 返回值是「输出数据」。

```meta-lisp
(define-type loss-fn-t
  (-> target-fn-t
      tensor-t tensor-t
      parameters-t
      scalar-t))
```

`loss-fn-t`
通过引入度量，把「寻找模型参数」问题，
转化为一个「求极值点」问题。
- 第一个参数是「模型函数」；
- 第二和第三个参数是「输入数据」和「输入数据」，
  这两个参数构成了「数据集」；
- 第四个参数是「模型参数」；
- 返回值是 loss，即对「预测数据」
  与实际「输出数据」之间差距的度量。

```meta-lisp
(define-type expectant-fn-t
  (-> tensor-t tensor-t
      parameters-t
      scalar-t))

(define-type objective-fn-t
  (-> parameters-t
      scalar-t))
```

`expectant-fn-t`
是 `loss-fn-t` 的 currying，
代表一个在等待数据集。

`objective-fn-t`
是 `expectant-fn-t` 的 currying，
代表「求极值点」问题的「目标函数」。

```meta-lisp
(claim gradient (-> objective-fn-t parameters-t parameters-t))
```

`gradient` 通过梯度下降来解决「求极值点」问题。

# 6: An Apple a Day

本章介绍一个机器学习技巧：
不要每次计算梯度的时候都用完整的数据集，
而是从数据集中取一个小的随机样本。

取样的另外一个原因是，
需要留一些真实数据不用于寻找参数，
而是用于检验模型的预测的数据是否符合真实数据。

> Using a small random sample of a few points from the data
> set produces a good enough approximation of loss, which
> can be used to revise `θ`. We refer to this sample as a
> _batch_ and its generation as _sampling a batch from the
> data set_.

> So, to sample a batch, we generate a few random indices,
> and then select the corresponding elements from `xs` and
> `ys`. We refer to these random indices as
>
>   _a batch of indices_

> **The Rule of Batches**
>
> A batch of indices consists of random indices that are
> natural numbers smaller than `(tlen t)`.

```scheme
(define samples
  (lambda (n s)
    (sampled n s (list))))

(define sampled
  (lambda (n i a)
    (cond
      ((zero? i) a)
      (else
       (sampled n (sub1 i)
         (cons (random n) a))))))
```

> So, now that we know how to randomly sample indices, how
> do we use these indices to get a batch from the data set?
>
> We need a new toy for this!

这里要引入一个新的 primitive 函数 `(trefs t b)`，
看来 primitive 函数都叫做 toy。

```scheme
(declare-hyper batch-size)

(define sampling-obj
  (lambda (expectant xs ys)
    (let ((n (tlen xs)))
      (lambda (θ)
        ;; b -- batch-indices
        (let ((b (samples n batch-size)))
          ((expectant (trefs xs b) (trefs ys b)) θ))))))
```

注意这里函数复合式的设计，
实现 `sampling-obj` 之后，
并不用修改 `gradient-descent` 的实现，
只需要在调用时把 `(expectant xs ys)`
改为 `(sampling-obj expectant xs ys)`。

```scheme
(with-hypers
   ((revs 1000)
    (α 0.01)
    (batch-size 4))
 (gradient-descent
  (sampling-obj
   (l2-loss line) line-xs line-ys)
  (list 0.0 0.0)))
```

如果考虑 currying，这其实是一个函数修饰器：

- 在 Sussman 关于如何灵活地编程的新书中，
  也有提到类似的技巧。

```meta-lisp
(define-type expectant-fn-t
  (-> tensor-t tensor-t
      parameters-t
      scalar-t))

(claim sampling-obj
  (-> expectant-fn-t expectant-fn-t))
```

> This kind of gradient descent where the
> objective function uses sampling is known as
>
>   _stochastic gradient descent_
>
> _Stochastic_ is another way of saying we use random
> numbers to determine our results. Using _samples_ as part
> of our objective function is what makes it stochastic.

> **The Law of Batch Sizes**
>
> Each revision in stochastic gradient descent uses only a
> batch of size `batch-size` from the data set and the ranks
> of the tensors in the batch are the same as the ranks of
> the tensors in the data set.

# 7: The Crazy “ates”

这一章讨论一个关于如何组织代码的工程问题：
即如何在 `revise` 的过程中，
给每个 parameter 增加附加信息来辅助 `revise`。

回顾 `gradient-descent`：

```meta-lisp dashed
(define-type objective-fn-t (-> parameters-t scalar-t))

(claim gradient
  (-> objective-fn-t parameters-t parameters-t))

(claim gradient-descent
  (-> objective-fn-t parameters-t parameters-t))

(define gradient-descent
  (lambda (obj θ)
    (let ((f (lambda (Θ)
               (map (lambda (p g)
                      (− p (* α g)))
                 Θ
                 (gradient obj Θ)))))
      (revise f revs θ))))
```

> One of the reasons why `gradient-descent` from frame 99:5
> is unable to get to its well-fitted `θ` with fewer
> revisions is because it has very little information to
> work from.
>
> Before we get to the details of that, what matters here is
> that we must find a way to hold this information and bring
> it up to date as the parameter is revised.
>
> The first thing to remember is that this extra information
> is associated with each parameter in `θ`.

> **The Law of Revisions**
>
> As long as we make sure that `gradient-descent` accepts an
> initial `θ` and results in a well-fitted `θ`, any
> reasonable way of revising it from the first to the last
> revision is okay.

首先引入 accompanied parameter，
用来保存对应于一个 parameter 的额外信息：

> Whenever a parameter is wrapped in a list, we refer to it as
>
>   _an accompanied parameter_

```scheme
(list p1 p2 p3 ...)
```

改为：

```scheme
(list (list p1) (list p2) (list p3) ...)
```

未来可能有：

```scheme
(list (list p1 ...) (list p2 ...) (list p3 ...) ...)
```

这就是为什么在参数命名上要区分小写的 `θ` 代表 parameters，
与大写的 `Θ` 代表 accompanied parameters。

由于小写的 theta 到大写的 theta 像是「吹气球」，
所以两个方向的转化函数分别叫做 "inflate" 和 "deflate"。

注意这里在函数式语言中实现「接口」（interface）的方式，
由于我们的语言中并没有 record 与 subtype，
所以我们并没有真的定义一个 interface：

```js
interface Representation {
  inflate,
  deflate,
  update,
}
```

而是把每个接口函数作为普通参数，
来在参数层面实现「依赖注入」（dependency injection）。

由于函数可以 currying，
所以这种实现方式用起来也是能在代码中体现意图的，
即「这一组函数，属于一个接口」这个意图。
并且，这样分散的参数传递是更灵活的。

- 唯一的缺点就是「依赖参数顺序」，
  当参数的数量很多时，我们需要能不依赖参数顺序来调用函数。
  这个问题可以通过设计新语法来解决，
  新语法可以专门处理「依赖参数顺序」问题。

> We use these three functions
>
>     inflate deflate update
>
> to generalize `gradient-descent`.
>
> Rather than scattering the three “ates” throughout the
> `gradient-descent`, we pass them to a more general
> `gradient-descent`:

```meta-lisp dashed
(define gradient-descent
  (lambda (inflate deflate update)
    (lambda (obj θ)
      (let ((f (lambda (Θ)
                 (update
                   Θ
                   (gradient obj (deflate Θ))))))
        (deflate
          (revise f revs
            (inflate θ)))))))
```

> We're going to simplify them.
> To do that, let's consider something
>
>   crazy

这里所说的 "crazy" 其实是一个 code smell，
也就是发现这些接口函数中都重复调用了 `map`，
应该把 `map` 抽出来，使得接口函数更简单：

- 注意，尽管 `update` 函数简化为了针对某一个 parameter 而计算。
  但是梯度 `gradient` 依然是就整个 parameters 计算的，
  即 objective 函数对每个 parameter 的偏导数。

```meta-lisp solid
(define gradient-descent
  (lambda (inflate deflate update)
    (lambda (obj θ)
      (let ((f (lambda (Θ)
                 (map update
                   Θ
                   (gradient obj
                     (map deflate Θ))))))
        (map deflate
          (revise f revs
            (map inflate θ)))))))
```

> **The Law of the Crazy “ates”**
>
> For any representation, the three “ates” are concerned
> with only one parameter and its accompaniments, and are
> not directly concerned with either `θ` or `Θ`.

用函数类型来描述「接口」就是：

```meta-lisp
(define-type parameter-t tensor-t)
(define-type parameters-t (list-t parameter-t))

(define-type (accompanied-parameter-t A)
  (pair-t parameter-t A))

(define-type (inflate-fn-t A)
  (-> parameter-t (accompanied-parameter-t A)))

(define-type (deflate-fn-t A)
  (-> (accompanied-parameter-t A) parameter-t))
```

这些函数其实是为 `update-fn-t` 服务的，
目的是把：

```meta-lisp
(define-type update-fn-t
  (-> parameter-t parameter-t
      parameter-t))
```

转化为：

- 第二个 `parameter-t` 参数为 gradient。

```meta-lisp
(define-type (update-fn-t A)
  (-> (accompanied-parameter-t A) parameter-t
      (accompanied-parameter-t A)))
```

这里可以看到，
每个 `update` 函数在做更新的时候已经有更多信息了，
扩展了 state passing 中的 state 的结构。

例子：

- `θ` 为 parameters，元素记为 `p`；
- `Θ` 为 accompanied-parameter，元素记为 `P`。

```scheme
(define naked-i (lambda (p) (let ((P p)) P)))
(define naked-d (lambda (P) (let ((p P)) p)))
(define naked-u (lambda (P g) (let ((p P)) (- p (* α g)))))
```

```scheme
(define lonely-i (lambda (p) (list p)))
(define lonely-d (lambda (P) (ref P 0)))
(define lonely-u (lambda (P g) (list (- (ref P 0) (* α g)))))
```

# 8: The Nearer Your Destination, the Slower You Become

上一章和这一章，完美的展示了，
如何先把代码打开，然后在修改代码。

> For each desired change,
> make the change easy (warning: this may be hard),
> then make the easy change.
>
> -- Kent Beck

由于接近极值点时梯度会逐渐减小到零，
所以如果 learning rate 适合开始阶段的梯度下降，
在接近极值点的时候，下降的速度就变慢了。

> The change that we make to a given parameter at each
> revision is known as the _velocity_ of descent.

注意，velocity 作为 change 是「加」到 parameter 上的。
「梯度下降」公式中的减号，应该被移到 velocity 中。

这里的方案是去积累整个梯度下降路径上的 velocity，
每次都乘上一个因子来减少积累的程度。

本章开头用「接力赛」中累积速度的比喻，
来解释这个 velocity 累加的方案。

> we should boost our velocity by adding some fraction `μ`
> of the velocity `v`, of the previous revision, to the
> change we expect to make in the current revision.

```scheme
(declare-hyper μ)
```

> The hyperparameter `μ` is between 0.0 and 1.0 and
> represents the decimal fraction of the previous velocity
> we want to retain for the next velocity.
>
> The recommended scalar for `μ` is usually about 0.9.

由于我们抽出来了接口函数，
所以实现新算法就是实现新接口：

```scheme
(define velocity-i (lambda (p) (list p (zeros p))))
(define velocity-d (lambda (P) (ref P 0)))
(define velocity-u
  (lambda (P g)
    (let ((v (- (* μ (ref P 1))
                (* α g))))
      (list (+ (ref P 0) v) v))))
```

> this form of gradient descent is known as
>
>  _momentum gradient descent_
>
> That's because we multiply the velocity `v` by a constant
> `μ`. The resulting expression is analogous to the formula
> of momentum in physics.

目前，为了测试这些学习算法确实能加快学习速度，
是通过调整 revision 次数 `revs` 来做测试的。

用 meta-lisp 实现机器学习框架时，
我们可以实现一些画图和动画函数，
这样可以更直观地看到不同算法的效果。

# 笔记：关于 momentum

问题 1：「梯度下降」的想法本来就要求我们在梯度减小时缩小步长。
这样的累积惯性的方式是否与「梯度下降」的想法相互矛盾？

momentum 确实不再保证「每一步的 step 都正比于当前梯度」。
它改变的是优化动态，而不是否定梯下降的基本思想。

普通梯度下降的问题：

- 在狭长峡谷中，垂直于峡谷方向会来回震荡；
- 在平坦区域或鞍点附近，梯度很小，前进会非常慢。

 需要区分「梯度小」和「接近极值」，
 梯度小不一定等于接近极值：

- 可能是平坦平台；
- 可能是鞍点附近；
- 可能是某些方向很平、另一些方向很陡的病态问题。

momentum 方法的作用类似低通滤波/惯性：

- 如果梯度方向持续一致，速度会累积，沿该方向加速；
- 如果梯度来回变号，历史项会相互抵消，抑制震荡；
- 在平坦区域，即使当前梯度很小，之前的速度还能让参数继续走一段。

所以它仍然使用梯度方向，只是不再「只看当前这一刻的梯度」。

使用 momentum 方法时，需要选择合适的参数，
否则在靠近极值点时反而会导致震荡的问题。

问题 2：为什么 momentum 方法可以类比物理学中的动量？

它之所以能类比物理中的 momentum，
是因为它和「带阻尼的粒子在势能面中运动」几乎同构。

普通梯度下降是：

```math
p(t+1) = p(t) - η * g(t)
```

梯度直接决定这一步走多远。

而这里：

```math
p(t+1) = p(t) + v(t+1)
```

梯度先影响速度，速度再影响位置。

速度有「惯性」，保留一部分旧速度。

更新速度时：

```math
v(t+1) = μ * v(t) - α * g(t)
```

其中 μ * v(t) 就是「旧速度被保留下来的一部分」。

- 如果 `μ = 0`，旧速度完全丢掉，退化成普通梯度下降。
- 如果 `0 < μ < 1` ，旧速度按比例衰减，但仍然存在。
- 如果 `μ` 接近 1，惯性很强，速度不容易立刻改变。

「速度不应该瞬间改变」这一点，
就接近「动量」的概念了。

负梯度相当于「力」或「加速度」。

项 `- α * g(t)` 相当于作用在粒子上的力。

所以这里真的是在模拟「滑滑梯」：

> 参数点像一个有质量的粒子，
> 在损失函数 `f` 构成的“地形”上滑动；
> 负梯度是重力/势能力，
> `μ` 是阻尼/摩擦，
> `α` 是力的强度或时间步。

连续形式可以写成带阻尼的运动方程：

```math
x'' + c * x' = − ∇f(x)
```

离散化后就会出现类似：

```math
v(t+1) = μ * v(t) - α * ∇f(p(t))
```

的形式。

在物理中，粒子有惯性，所以：

- 如果力持续朝同一方向，速度会累积，粒子加速；
- 如果力来回变号，惯性会平滑方向，减少震荡；
- 在平坦区域，即使当前力很小，
  之前积累的速度还能让粒子继续走一段。

问题 3：为什么说「动量」的概念，
蕴含了「速度不应该瞬间改变」这一点？

因为物理里的「动量」是一个「状态量 + 惯性」的结构：
动量 `p = m * v` 是物体运动状态的一部分，
而力改变的是动量的变化率，不是直接指定速度。

这个「状态量」不只是包含速度，还包括「质量」，
所以用「动量」表示。

「力改变的是动量的变化率」就是「惯性」概念本身。

总结：就这个 momentum 方法的讨论来看，
发现某个已有方案（梯度下降）中的问题，
并且找到解决方案的过程，是高度依赖知识与经验的。
并且发现问题与求解问题同样重要。

这里所依赖的知识与经验，
正好是物理学的知识与经验。

# Interlude IV: Smooth Operator

> Before we look at other update algorithms,
> we must understand
>
>   _smoothing_

```scheme
(define smooth
  (lambda (decay-rate average g)
    (+ (* decay-rate average)
       (* (− 1.0 decay-rate) g))))
```

> where `decay-rate` must always be a scalar between 0.0 and
> 1.0, `average` is a historically-accumulated average, and
> `g` is a gradient. Both `average` and `g` must be tensors
> of the same shape.

> Here are the original seven scalars from frame 4
>
>   50.3 22.7 4.3 2.7 1.8 2.2 0.6
>
> and the historical averages after they have all been
> smoothed
>
>   5.03 6.8 6.55 6.16 6.07 5.64 5.14
>
> Compare the smoothed seven scalars to the original seven
> scalars.
>
> The smoothed are much smoother than the original
> scalars. In other words, the smoothed scalars don't vary
> as much as the original scalars and the variations between
> them are much gentler.
>
> Repeatedly invoking smooth over these scalars “averages”
> out variations by blending historical scalars with newer
> ones.

decay-rate 0.9 的意思是：
取 90% 历史平均值，以及新数的 10%，
作为新的历史平均值。

> We refer to `decay-rate` as the _rate of contribution_.
> The contribution of earlier items decays as more items are
> incorporated.

> So, _smooth_ seems to be a way of incorporating historical
> information that is less relevant as we move forward.

# 9: Be Adamant

> The velocity-based update algorithm from frame 149:21
> improves the velocity of a revision by borrowing some
> velocity from the preceding revision.

上一章的算法利用「惯性」与「滑滑梯」模型。

> But there are other ways to improve the velocity of a
> revision. These algorithms work by modifying the fraction
> of the gradient used at each revision.

这一章要在 learning rate 上做文章，
也就是这里所说的 "fraction"。

问题：这一章的算法是否也与某个物理模型相对应？

> Because α (learning rate) represents the fraction of the
> gradient we're going to use as our velocity, another
> approach to addressing this problem is to make this
> fraction _adaptive_.
>
> Adaptive here means that the fraction is decided based on
> the gradient and its historical values.

gradient 的历史决定 learning rate，
应该如何决定呢？
就是使用 gradient「历史平方平均数」的倒数，
也就是平方（为了取正数）的「历史平均值」的平方根的倒数。

也就是要调用上一个 interlude 的 `smooth` 函数，
因此需要一个新的 hyperparameter 代表 decay rate：

```scheme
(declare-hyper β)
```

```scheme
(define rms-i (lambda (p) (list p (zeros p))))
(define rms-d (lambda (P) (ref P 0)))
(define rms-u
  (lambda (P g)
    (let ((r (smooth β (ref P 1) (square g))))
      (let ((α (÷ α (+ (square-root r) ϵ))))
        (list (- (ref P 0) (* α g)) r)))))
```

其中，`ϵ` 是为了避免 0 做除数的 _stabilizer_。

我们还是需要起始的 `learning-rate` 这个常数，
但是不用再纠结它的取值了，
因为我们将用历史数据来计算 `adaptive-learning-rate`。

> This version of gradient-descent has the somewhat cryptic
> name _RMSProp_.
>
> The term _RMS_ stands for _root mean square_, which
> reflects the fact that we use the _mean_ (i.e., the
> smoothed historical average) of the _squares_ and then
> take its _square root_. The suffix Prop is a contraction
> of the term _back propagation_.

并且可以把这里修改 `learning-rate` 的技巧，
和前一章的 momentum gradient descent 结合起来用，
得到 ADMA 算法。

```scheme
(define adam-i
  (lambda (p)
    (let ((v (zeros p)))
      (let ((r v))
        (list p v r)))))
(define adam-d (lambda (P) (ref P 0)))
(define adam-u
  (lambda (P g)
    (let ((r (smooth β (ref P 2) (square g))))
      (let ((α (÷ α (+ (square-root r) ϵ)))
            (v (smooth μ (ref P 1) g)))
        (list (- (ref P 0) (* α v)) v r)))))
```

> The name of this algorithm, Adam, is short for _adaptive
> moment estimation_.  It is _adaptive_ because it uses an
> adaptive learning rate.
>
> The accompaniment `v` is known as the gradient's 1st
> moment and `r` its 2nd moment.

> **The Law of Gradient Descent**
>
> The `θ` for a target function is learned by using one of
> the gradient descent functions.

# 笔记：继续追问物理类比

回答上一章开头的疑问：
这一章的算法 RMSProp 和 ADAM，
是否也与某个物理模型相对应？

momentum gradient descent：
对应带惯性/阻尼的粒子在势能面中运动。

RMSProp：
没有显式速度状态，
更像过阻尼粒子 + 随时间/方向变化的自适应阻尼。

> 粒子在势能面中运动，受到的负梯度是力；
> 但这个介质的阻力不是常数，
> 而是根据该方向最近受力幅度的历史调整。
> 力持续很大时，阻力增大、步长减小；
> 力很小时，阻力减小、步长相对增大。

RMSProp 相当于一个过阻尼粒子，
其阻力系数正比于最近梯度幅值的 RMS。

Adam：
可以类比为同时带惯性和自适应阻尼/质量的粒子，
但这里的 "moment" 是统计矩，不是物理动量；
这个物理模型是构造出来的类比，不是算法的直接来源。

- momentum = 物理里的「动量/惯性」；
- moment = 统计里的「矩」。

「统计矩」是统计学中与随机变量相关的概念。

比如：

- 一阶原点矩：`E[X]`，就是均值；
- 二阶原点矩：`E[X^2]`，就是均方值；
- 方差是中心二阶矩：`E[(X − EX)^2]`。

「矩」是描述一个分布的特征量：
均值描述中心位置，
均方描述幅度/尺度。

把当前梯度 `g(t)` 看成一个随训练过程变化的随机量，
Adam 维护两个指数移动平均：

```math
v(t) = smooth(μ, v(t-1), g(t))
r(t) = smooth(β, r(t-1), g(t)^2)
```

它们分别近似：

```math
v(t) ≈ E[g(t)]
r(t) ≈ E[g(t)^2]
```

所以：

- `v` 是梯度的一阶矩估计，即梯度的平滑均值，
  表示「最近梯度大致朝哪、有多大」；
- `r` 是梯度平方的二阶矩估计，即梯度的平滑均方，
  表示「最近梯度的典型幅度平方」。

更新时用 `v` 除以 `r` 的平方根，
也就是用一阶矩给方向，用二阶矩给尺度归一化。

- 「归一化」可以让我们避免在梯度整体变大或变小时，
  调整 learning rate 这个超参数。

它之所以有「惯性」效果，
是因为用了指数移动平均，
保留了历史信息；
但「一阶矩」这个名字来自统计，不来自物理。

利用 Hessian 矩阵（精确曲率），
牛顿法这类二阶优化算法，
可以直接计算出理想的更新步长：

```math
ϵ = −H^−1 ∇f(x)
```

理论上能更快地直达局部最小值。

可以理解为 RMSProp 和 Adam 方法，
用了一个非常粗略的近似来代替真正的 Hessian 矩阵。

参考：

- [DeepSeek / 关于机器学习的物理模型](https://chat.deepseek.com/share/vdszu1cyzh8rg4pixp)

# Interlude V: Extensio Magnifico!

在之前简单的「逐点扩展」之外，
这一章学习如何实现更灵活的，
依赖于 tensor 的 rank 的函数扩张。

判断 rank 的辅助函数：

```meta-lisp
(claim of-rank? (-> int-t tensor-t bool-t))
(define of-rank?
  (lambda (n t)
    (cond
      ((zero? n) (scalar? t))
      ((scalar? t) #f)
      (else (of-rank? (sub1 n) (tref t 0))))))
```

> ... when extending a function `f`, we must also accept its
> _base rank_ `n` as an argument.

```meta-lisp
(claim ext1
  (-> (-> tensor-t tensor-t) int-t
      (-> tensor-t tensor-t)))
(define ext1
  (lambda (f n)
    (lambda (t)
      (cond
        ((of-rank? n t) (f t))
        (else (tmap (ext1 f n) t))))))
```

> The function `tmap` takes a function `f` and a tensor `t`
> as arguments, and invokes `f` on every element of `t` and
> assembles the results into a tensor.

```meta-lisp
(claim tmap
  (-> (-> tensor-t tensor-t)
      tensor-t
      tensor-t))
```

使用 `ext1` 来扩展固定 base rank 的函数：

```scheme
(define square-root (ext1 square-root-0 0))
(define zeros (ext1 (lambda (x) 0.0) 0))
(define sum (ext1 sum-1 1))
```

注意，我们没法在类型系统中表达 tensor 的 shape 和 rank，
因此 `square-root` `sum-1` 这些函数，
都会在输入 tensor 的 rank 不匹配时报错。

问题：如果有 dependent type，
可否在类型系统中表达 tensor 的 shape？

也许在 dependent type 中，
`flatten-2` 的类型可以表达为：

```meta-lisp
(claim flatten-2
  (forall* ((m int-t)
            (n int-t))
    (-> (tensor-t (shape m n))
        (tensor-t (shape (* m n))))))
```

而 `tmap` 的类型可以表达为：

```meta-lisp
(claim tmap
  (forall* ((n nat-t) (s1 shape-t) (s2 shape-t))
    (-> (-> (tensor-t s1) (tensor-t s2))
        (tensor-t (cons n s1))
        (tensor-t (cons n s2)))))
```

`ext1` 的类型可以表达为：

```meta-lisp
(claim ext1
  (forall* ((s1 shape-t) (s2 shape-t))
    (-> (-> (tensor-t s1) (tensor-t s2))
        (forall* ((u shape-t))
          (-> (tensor-t (append u s1))
              (tensor-t (append u s2)))))))
```

用 `ext1` 扩展 `flatten-2`：

```scheme
(define flatten (ext1 flatten-2 2))
```

为了实现二元函数的扩展函数 `ext2`，
还需要一些辅助函数：

```meta-lisp
(claim rank>
  (-> tensor-t tensor-t
      bool-t))
(define rank>
  (lambda (t u)
    (cond
      ((scalar? t) #f)
      ((scalar? u) #t)
      (else (rank> (tref t 0) (tref u 0))))))

(claim of-ranks?
  (-> int-t tensor-t
      int-t tensor-t
      bool-t))
(define of-ranks?
  (lambda (n t m u)
    (cond
      ((of-rank? n t) (of-rank? m u))
      (else #f))))
```

> Now, we're ready to define `ext2`.
>
> It is similar in its basic structure to `ext1`, but
> because the base function that is being extended has two
> arguments instead of one, we need _two_ base ranks

```meta-lisp
(claim ext2
  (-> (-> tensor-t tensor-t tensor-t) int-t int-t
      (-> tensor-t tensor-t tensor-t)))
(define ext2
  (lambda (f n m)
    (lambda (t u)
      (cond
        ((of-ranks? n t m u) (f t u))
        (else
         (desc (ext2 f n m) n t m u))))))
```

`desc` 是 "descend into tensor" 的意思：

```meta-lisp
(claim desc
  (-> (-> tensor-t tensor-t tensor-t)
      int-t tensor-t
      int-t tensor-t
      tensor-t))
(defien desc
  (lambda (g n t m u)
    ;; (shape T...) (shape S... U...) ->
    ;; (shape S... T... U...)
    ((of-rank? n t) (desc-u g t u))
    ;; (shape S... T...) (shape U...) ->
    ;; (shape S... T... U...)
    ((of-rank? m u) (desc-t g t u))
    ;; (shape L T...) (shape L U...) ->
    ;; (shape L T... U...)
    ;; - 这一步是一个特殊的对 shape 中具体 tlen
    ;;;  的 pattern match。
    ((eq? (tlen t) (tlen u)) (tmap-2 g t u))
    ;; (shape S... R1...) (shape R2...) ->
    ;; (shape S... R1... R2...)
    ;; - R1... 和 R2... 长度相等。
    ((rank> t u) (desc-t g t u))
    ;; (shape R1...) (shape S... R2...) ->
    ;; (shape S... R1... R2...)
    ;; - R1... 和 R2... 长度相等。
    (else (desc-u g t u))))

(claim desc-t
  (-> (-> tensor-t tensor-t tensor-t)
      tensor-t tensor-t
      tensor-t))
(define desc-t
  (lambda (g t u)
    (tmap (lambda (et) (g et u)) t)))

(claim desc-u
  (-> (-> tensor-t tensor-t tensor-t)
      tensor-t tensor-t
      tensor-t))
(define desc-u
  (lambda (g t u)
    (tmap (lambda (eu) (g t eu)) u)))
```

其中 `tmap-2` 类似于 `tmap`：

```meta-lisp
(claim tmap-2
  (-> (-> tensor-t tensor-t tensor-t)
      tensor-t tensor-t
      tensor-t))
```

这里 `desc` 的定义是很特殊的，
其中所有 clause 都是判断 rank，
只有第三个 clause 判断 `tlen`，
这可能只是为了 `dot-product-1-1` 可以被正确扩展。

改善：也许，应该不要有这种特殊处理，
而是分出来两个行为不同的 `ext2` 函数。

最简单的有 `ext2` 函数是：

- 这是一种 extra shape `u` 相同的 `ext2`，
  只用到了 desc 的第三个 clause，
  即调用 `tmap-2` 的 clause。

```meta-lisp
(claim ext2
  (forall* ((s1 shape-t) (s2 shape-t) (s3 shape-t))
    (-> (-> (tensor-t s1) (tensor-t s2) (tensor-t s3))
        (forall* ((u shape-t))
          (-> (tensor-t (append u s1))
              (tensor-t (append u s2))
              (tensor-t (append u s3)))))))
```

使用这里的 `ext2` 的例子：

```scheme
(define + (ext2 +-0-0 0 0))
(define * (ext2 *-0-0 0 0))
(define dot-product (ext2 dot-product-1-1 1 1))
```

> We can use `ext2` in other ways. For example, we can
> define a function `*-2-1`

```scheme
(define *-2-1 (ext2 * 2 1))
```

注意，`*-2-1` 是一种特殊的逐点扩张，而不是矩阵向量乘法。

> We're using different base ranks. This means that `*-2-1`
> descends into both its arguments until it has reached a
> tensor-2 in its first argument, and a tensor-1 in its
> second argument, and then invokes `*` only on them.

比如下面观察 `*-2-1` 对 shape 的影响：

- 可以发现，情况是非常复杂的，
  是依赖于 `desc` 的具体定义的。
  这种复杂的情况可能应该被避免，
  所以我们也许应该直接用针对特殊 rank 的 tensor 函数。

```meta-lisp
(shape m n) (shape n) -> (shape m n)
(shape a m n) (shape n) -> (shape a m n)
(shape m n) (shape b n) -> (shape b m n)

;; 由于 `desc` 的定义中的第三个 tlan 相关的 clause，
;; 我们会有下面的（也许是不合理的）结果：
(shape a m n) (shape a b n) -> (shape a b m n)
(shape a m n) (shape b n) -> (shape a b m n)

;; 也许应该要求相对于两个 base rank 的 extra rank 相等时，
;; 才使用 tmap-2，从而达到下面的效果：
(shape a m n) (shape a n) -> (shape a m n)

;; 而按照当前的定义，我们将得到：
(shape a m n) (shape a n) -> (shape a a m n)
```

问题：可否用 dependent type 给这一章中出现的，
动态性很强的函数以类型？
比如 `tmap` `tmap-2` `ext1` `ext2`。

# 10: Doing the Neuron Dance

> So far, our target functions have been very limited.
>
> Functions like `line`, `quad`, and `plane` use only a
> small number of parameters, and are suitable for only
> certain kinds of data sets that can be modeled by these
> simple functions.
>
> If we have more complex target functions, we could teach
> them to recognize irises and other things using data sets
> that consist of appropriately labeled images.
>
> Or, we could teach them to recognize objects, faces, and
> other interesting features in images. Or, understand
> speech, or written language, or do many other things that
> are otherwise difficult for machines to do.

下面介绍用来构造复杂「模型函数」的基础函数：

```meta-lisp
(claim rectify-0 (-> scalar-t scalar-t))

(define rectify-0
  (lambda (s)
    (cond
      ((< s 0.0) 0.0)
      (else s))))

(claim rectify (-> tensor-t tensor-t))

(define rectify (ext1 rectify-0 0))
```

> Nonlinear functions like rectify are referred to as
> _deciders_. They make a small decision about their
> arguments and transfer the decision to their result.
>
> Otherwise known as _activation functions_. We use the term
> _deciders_ here to emphasize their intent.

称 activation functions 为 deciders，
activation 来自「神经网络」的比喻，
但是 decider 这样的命名更接地气。

> Using a decider as one of the smaller functions in our
> collection of functions allows us to make tiny decisions
> involving just a few parameters that assimilate into a
> final decision such as what kinds of irises we have.

下面介绍带有「模型参数」的基本函数 `linear-1-1`：

- 与之前的 `plane` 完全一样。
  其实是一个用来形成「线性组合」的函数。

```meta-lisp
(define linear-1-1
  (lambda (t)
    (lambda (θ)
      (+ (dot-product (ref θ 0) t)
         (ref θ 1)))))
```

这里 `-1-1` 后缀的意思是 `t` 与 `(ref θ 0)` 都是 tensor-1。

> We compose the non-parameterized, nonlinear decider
> `rectify` with `linear-1-1` to get this parameterized
> nonlinear function, `relu-1-1`

```meta-lisp
(define relu-1-1
  (lambda (t)
    (lambda (θ)
      (rectify ((linear-1-1 t) θ)))))
```

> The name `relu` is short for _rectifying linear unit_.
>
> It rectifies the scalar result of `linear-1-1`.

翻译为「整流线性单元」，
来自电子学中的「整流」（rectification），
是把交流电变成直流电，让电流基本只往一个方向流。
对信号做「整流」，就是只保留正值、把负值压掉。

下面对 "weight" 这个概念的解释，
是以对 "decider" 的解释为铺垫的。
看似简单的解释，其实是很有本领的。

> The function `relu-1-1` makes a _weighted decision_ about
> its argument tensor `t`.
>
> Each element of the tensor `θ[0]` is known as a
> _weight_. Each weight decides how much the corresponding
> element in the argument matters in the final decision.
>
> The closer a weight is to `0.0`, the less that element in
> the argument matters.
>
> It is known as a _bias_. It is similar to `b` also from
> frame 22:11.
>
> The bias parameter shifts the point at which `rectify`
> makes its decision to result in `0.0`.

之前直线的方程参数名为 `w` 和 `b`，
正是因为有 weight 和 bias 的意思。

> Functions like relu are known as _artificial neurons_.
> Each neuron has a linear part, like `linear-1-1`,
> and a nonlinear decider like `rectify`.

> **The Rule of Artificial Neurons**
>
> An artificial neuron is a parameterized linear function
> composed with a nonlinear decider function.

> Let's see an illustration of how multiple uses of relus
> can be combined to do more interesting things.

生物学类比：

> The function `relu-1-1` is a simplified model of how real
> neurons in the brain work.
>
> This is also why our compositionally constructed target
> functions are known as _neural networks_, or neural nets
> for short.

用一些例子建立 `relu` 函数的直觉。

下面可以用据勒贝格积分来说明，
参数不同的 `relu` 函数的线性组合，
可以用来模拟任意函数：

首先，两个 `w` 参数相同 `b` 参数不同的 `relu` 相减，
可以得到一个 `half-strip`，
即向右无限延伸的条状函数。

```meta-lisp
(define half-strip
  (lambda (x θ)
    (- ((relu-1-1 (@tensor x)) (@list (ref θ 0) (ref θ 1)))
       ((relu-1-1 (@tensor x)) (@list (ref θ 0) (ref θ 2))))))
```

其次，两个高度相同的 `half-strip` 相减，
可以得到一个 `full-strip`，
即一个两边都有边界的条状函数，
像是一个矮的梯形台子。

```meta-lisp
(define full-strip
  (lambda (x θ)
    (- (half-stripe x (@list (ref θ 0) (ref θ 1) (ref θ 2)))
       (half-stripe x (@list (ref θ 3) (ref θ 4) (ref θ 5))))))
```

这些条状函数可以堪称是勒贝格积分中的微元，
只要有足够多的参数，也就是足够多的 `relu` 的线性组合，
就可以用来拟合任意函数。

> Just how interesting a function we can come up with is
> usually estimated by the number of parameters available
> for us to update and the number of invocations of
> `relu-1-1` we rely on.

如此得到的是「局部线性近似」（piecewise-linear approximation）。

> The results are known as the theorems of
> _universal approximation_.

当然，模仿勒贝格积分的方式，
只是拟合函数时使用的笨办法。
实际应用时，是给出足够多的参数，
然后用数据集与机器学习来寻找最佳拟合参数。

# 笔记：生物学类比

最初的生物学类比使用「阶跃函数」（Step Function），
体现了生物神经元「全有或全无」的放电特性。

`relu` 作为 activation function 没有饱和的正值部分，
可以理解为：输入刺激越强，
神经元的「放电频率」（Firing Rate）就越高。

作为神经元的简化模型 `relu` 忽略了时间动态。
真实的神经元活动，
涉及膜电位随时间的积分、不应期、动作电位的精确时序等，
而 ReLU 是一个静态的、无记忆的函数。

相对的，有「脉冲神经网络」（Spiking Neural Network, SNN），
其中信息不仅编码在「发了多少个脉冲」里，
更关键的是编码在「在什么时刻发放脉冲」中。

SNN 的基本单元是「脉冲神经元」。
最常用的是「泄漏积分点火」（Leaky Integrate-and-Fire, LIF）。
它的工作方式高度仿生：

- 积分（Integrate）：接收输入脉冲，膜电位累积。
- 泄漏（Leaky）：膜电位会随时间自然衰减。
- 点火（Fire）：当膜电位超过阈值，
  神经元发放一个脉冲，然后 reset。

如何训练这种神经网络是难点。

# 11: In Love with the Shape of Relu

这一章学习神经网络的 layer。

> We can think of a _layer_ as a group of neurons (like
> `relu-1-1`) that all operate on the same tensor.
>
> More technically, a layer is made up of a _layer function_
> and a `θ` that contains parameters for the layer function.

layer 也是一个 target 函数，
把多个 neuron 组合成一个 layer 时，
neuron 的参数也要组合起来。

比如下面的 target：

- 输入 shape 是 `(list 7)`；
  输出 shape 是 `(list 4)`。

- 两个参数的 shape 分别是：
  - weight `(list 4 7)`；
  - bias `(list 4)`。

```meta-lisp
(lambda (t)
  (lambda (θ)
    (let ((w (ref θ 0)) (b (ref θ 1)))
      (@tensor
        ((relu-1-1 t) (@list (tref w 0) (tref b 0)))
        ((relu-1-1 t) (@list (tref w 1) (tref b 1)))
        ((relu-1-1 t) (@list (tref w 2) (tref b 2)))
        ((relu-1-1 t) (@list (tref w 3) (tref b 3)))))))
```

> Layers with this structure are known as _dense layers_.
>
> Also known as _fully-connected layers_.

「全连接层」（fully-connected layers），
「稠密层」（dense layers）。

假设用 dependent type，那么可以定义 `dense-layer-fn-t`：

- `n` 是输入 tensor-1 的长度。
- `m` 是 neuron 的个数，也是输出 tensor-1 的长度。

```meta-lisp
(claim dense-layer-fn-t (-> nat-t nat-t type-t))

(define (dense-layer-fn-t n m)
  (-> (tensor-t (@list n))
      (tuple-t
        (@list
          (tensor-t (@list m n))
          (tensor-t (@list m))))
      (tensor-t (@list m))))
```

> We say that the _width_ of this layer is `m`.

关于类型 dense layer 的类型：

> **The Law of Dense Layers**
>     (Initial Version)
>
> A dense layer function invokes `m` neurons on an
> `n`-element input tensor-1 and produces an `m`-element
> output tensor-1.

我不理解下面的 "in a single invocation of `*-2-1`" 是什么意思。

> **The Law of Dense Layers**
>     (Final Version)
>
> A dense layer function invokes `m` neurons on an
> `n`-element input tensor-1 that produces an `m`-element
> output tensor-1 in a single invocation of `*-2-1`.

假设 dependent type，看 `*-2-1` 的类型：

```meta-lisp
(claim *-2-1
  (forall* ((m nat-t)
            (n nat-t))
    (-> (tenser-t (@list m n)) (tenser-t (@list n))
        (tenser-t (@list m n)))))
```

`dot-product-2-1` 是矩阵作用于向量：

```meta-lisp
(claim dot-product-2-1
  (forall* ((m nat-t)
            (n nat-t))
    (-> (tenser-t (@list m n)) (tenser-t (@list n))
        (tenser-t (@list m)))))

(define dot-product-2-1
  (lambda (w t)
    (sum (*-2-1 w t))))
```

例子：

```meta-lisp
(the (tenser-t (@list 2))
  (dot-product-2-1
    (the (tenser-t (@list 2 3))
      (@tenser
        (@tenser 2.0 1.0 3.1)
        (@tenser 3.7 4.0 6.1)))
    (the (tenser-t (@list 3))
      (@tenser 1.3 0.4 3.3))))
;; => (@tenser 13.23 26.54)
```

> Here is `linear`, which is similar to `linear-1-1` from
> frame 197:14, except that it uses `•-2-1` instead of `•`.

```meta-lisp
(claim linear
  (forall* ((m nat-t)
            (n nat-t))
    (-> (tensor-t (@list n))
        (tuple-t
          (@list
            (tensor-t (@list m n))
            (tensor-t (@list m))))
        (tensor-t (@list m)))))

(define linear
  (lambda (t)
    (lambda (θ)
      (+ (dot-product-2-1 (ref θ 0) t)
        (ref θ 1)))))
```

> We now define the layer function `relu`, which is similar
> to `relu-1-1` from frame 198:17, except that it uses
> `linear` instead of `linear-1-1`

```meta-lisp
(claim relu
  (forall* ((m nat-t)
            (n nat-t))
    (-> (tensor-t (@list n))
        (tuple-t
          (@list
            (tensor-t (@list m n))
            (tensor-t (@list m))))
        (tensor-t (@list m)))))

(define relu
  (lambda (t)
    (lambda (θ)
      (rectify ((linear t) θ)))))
```

也就是说，由于 `relu-1-1` 的定义中已经带有线性组合函数了。
所以为了形成 layer，也就是形成 `relu-1-1` 的线性组合，
修改其中的线性组合函数 `linear-1-1` 就可以了。

> The list of shapes of the tensor-2 and
> tensor-1 parameters necessary for a layer is
> known as the _shape list_ of the layer.

其实就是说把类型：

```meta-lisp
(tuple-t
  (@list
    (tensor-t (@list m n))
    (tensor-t (@list m))))
```

简化为：

```meta-lisp
(@list
  (@list m n)
  (@list m))
```

也可以定义 `layer-t`：

```meta-lisp
(define (layer-t shape-list)
  (tuple-t (list-map shape-list tensor-t)))
```

使得：

```meta-lisp
(assert-equal
  (layer-t
    (@list
      (@list m n)
      (@list m)))
  (tuple-t
    (@list
      (tensor-t (@list m n))
      (tensor-t (@list m)))))
```

> A _network function_ assembles layer functions together so
> that the output of one layer becomes the input to the next
> layer.

这就是「可组合」的好处：
network function 和 layer function 一样，
也是一种特殊的 target function。

```meta-lisp
(define 1-relu
  (lambda (t)
    (lambda (θ)
      ((relu t) θ))))

(define 2-relu
  (lambda (t)
    (lambda (θ)
      ((relu
         ((relu t) θ))
       (list-drop θ 2)))))

(define 3-relu
  (lambda (t)
    (lambda (θ)
      ((2-relu
         ((relu t) θ))
       (list-drop θ 2)))))
```

这里用了一些篇幅来处理 `k-relu` 的 currying，
看来这个可能是学生所反馈的难点。

注意 `k-relu` 是带有显式 `k` 参数的，
而不是直接用 `θ` 的长度：

```meta-lisp
(define k-relu
  (lambda (k)
    (lambda (t)
      (lambda (θ)
        (cond
          ((zero? k) t)
          (else
           (((k-relu (sub1 k))
             ((relu t) θ))
            (list-drop θ 2))))))))
```

这某种程度上说明了自动 currying 的重要性。

在带有自动 currying 的 meta-lisp 中，
可以直接写最初的最清晰的版本：

```meta-lisp
(define (k-relu k t θ)
  (cond
    ((zero? k) t)
    (else
     (k-relu (sub1 k)
             (relu t θ)
             (list-drop θ 2)))))
```

> It's time for a slightly bigger example. Let's take a
> 3-layer network where the input is a tensor-1 of shape
>
>  (list 32)
>
> and the width of
>
>   the first dense layer is 64
>   the second dense layer is 45
>   the third dense layer is 26
>
> What is the network function for this network?

其类型标注可以写成：

```meta-lisp
(the
  (tuple-t
    (@list
      (tensor-t (@list 64 32))
      (tensor-t (@list 64))
      (tensor-t (@list 45 64))
      (tensor-t (@list 45))
      (tensor-t (@list 26 45))
      (tensor-t (@list 26))))
  (k-relu 3))
```

或：

```meta-lisp
(the
  (layer-t
    (@list
      (@list 64 32)
      (@list 64)
      (@list 45 64)
      (@list 45)
      (@list 26 45)
      (@list 26)))
  (k-relu 3))
```

> Together `(k-relu 3)` and this list of shapes fully
> describe our example neural network.

# 12: Rock Around the Block

前一章定义的 `k-relu`，给定了 `k` 之后，
对所接受的 parameters 完全没有约束，
parameters 的 shape list 必须作为分离的 metadata 给出，
这一章我们改进这一点。

> While this separation is sometimes useful, it is more
> convenient when defining large and complex networks, to
>
>   define the layer functions and shapes together for each
>   layer
>
> and then
>
>   _stack the layers_ to combine them into a single network
>   function and a single list of shapes

这里的 "define layer and shapes together"，
就是类型系统的思想：

> The principle of type theory is:
>
> We should study **terms** and **types** together.
>
> -- Xie Yuheng

> We begin by introducing _blocks_.
>
> A _block_ is short for _network building block_.
>
> A block associates a layer function with its shape list.

在 scheme 中用 list：

```scheme
(define block
  (lambda (fn shape-lst)
    (list fn shape-lst)))
```

如果是在 meta-lisp 中，可以用 `define-struct`：

```meta-lisp
(define-type target-fn-t
  (-> tensor-t parameters-t tensor-t))

(define-type shape-list-t
  (list-t (list-t nat-t)))

(define-struct block-t
  (fn target-fn-t)
  (shape-list shape-list-t))
```

> Now let's see the real magic in these blocks.
>
> As frame 233:71 shows, a neural network is fully described
> by a network function and a shape list.

> Oh, that means a neural network can also be a block!
>
> So stacking blocks together also produces another block.

定义 block 之间的 `block-stacks`，
使得我们可以做如下调用：

```meta-lisp
(block-stacks
  (@list
    (block relu
      (@list
        (@list 64 32)
        (@list 64)))
    (block relu
      (@list
        (@list 45 64)
        (@list 45)))
    (block relu
      (@list
        (@list 26 45)
        (@list 26)))))
```

> **The Law of Blocks**
>
> Blocks can be stacked to form bigger blocks
> and complete networks.

> We can also define functions that produce specific kinds
> of blocks. Here's a useful one

```meta-lisp
(define dense-block
  (lambda (n m)
    (block relu
      (@list
        (@list m n)
        (@list m)))))
```

然后就可以直接写：

```meta-lisp
(block-stacks
  (dense-block 32 64)
  (dense-block 64 45)
  (dense-block 45 26))
```

# 13: An Eye for an Iris

"iris" 同时有「虹膜」和「鸢尾花」的意思，
词源是希腊语中的「彩虹」。

所以这里「识别鸢尾花的眼睛」又是文字游戏。

> 埃德加叔叔的花园里有 150 株鸢尾花，来自 3 个不同物种：
>
>   山鸢尾（Iris setosa）
>   变色鸢尾（Iris versicolor）
>   维吉尼亚鸢尾（Iris virginica）
>
> 每个物种各有 50 株。

这里所用的是真实数据集。
由植物学家 Edgar Anderson 在 1935 年采集，
被统计学家 R.A. Fisher 在 1936 年论文中使用。

> He takes a flower from each plant, and measures
>
>   the width and length of the sepals
>   the width and length of the petals
>
> and he records the species of the plant from which the
> flower has grown.
>
> Uncle Edgar believes that these four scalars are enough to
> correctly classify an iris according to its species.

术语：

- calyx -- 花萼
- sepal -- 萼片
- petal -- 花瓣

> Here is an entry in Uncle Edgar's data set
>
>   Petal Length: 5.1 cm.
>   Petal Width: 3.5 cm.
>   Sepal Length: 1.4 cm.
>   Sepal Width: 0.2 cm.
>   Species: Setosa

> We rewrite this entry in our iris data set as
>
>   x: [5.1 3.5 1.4 0.2]
>   y: Setosa
>
> We cannot use this data set directly with our functions
> yet. We must _encode_ a set of discrete species as a
> tensor.

> Since we have 3 species, we use a tensor1 of length 3,
> assigning an index to each species.
>
> So, for example, we say that
>
>   index 0 corresponds to Setosa
>   index 1 corresponds to Versicolor
>   index 2 corresponds to Virginica

encoding 的方式不是用 index 本身，
而是 one-hot encoding：

- [1.0 0.0 0.0] -- Setosa
- [0.0 1.0 0.0] -- Versicolor
- [0.0 0.0 1.0] -- Virginica

因为如果用 0 1 2 这三个 index 来编码，
这三个 index 之间的顺序关系，
会预设原来数据中所没有的信息，
会影响机器学习的结果。

而 one-hot encoding 是对称的。

one-hot 向量就是标准基向量，
其分量由 Kronecker delta 给出。

one-hot encoding 中的数字，
可以理解为 _degrees of belief_。

> _Degrees of belief_ is the confidence we have about a
> certain statement.

机器学习的问题描述：

> How can we  define a function to  automatically classify a
> new iris if we know only its measurements?

机器学习的方案描述：

> We must find a target function whose `θ` can be learned
> using gradient descent on Uncle Edgar's data set.

> We begin by designing a network made from dense layers
> like in chapter 12.

我们对 output tensor 是有「解释」的，
output tensor 作为 one-hot 编码，
每个元素都被解释为属于一个分类的「致信度」。

但是对于 dense layers 的中间层神经元，
我们是没有解释的。
假设学习到了中间层神经元的参数，
我们可否用「形式概念分析」（Formal Concept Analysis，FCA），
来发现中间层神经元所代表的「概念」？

关于深度神经网络模型的设计：

> In general, the layers closer to the input are wider than
> the layers closer to the output.
>
> The layers closer to the input are responsible for
> learning some of the more primitive characteristics of the
> data set, and the layers closer to the output learn more
> advanced characteristics based on the output produced by
> the earlier layers.

```meta-lisp
(define iris-network
  (stack-blocks
    (@list
      (dense-block 4 6)
      (dense-block 6 3))))
```

0.0 可以作为初始 bias，
但是不能作为初始 weights。
因为如果所有神经元的起始 weights 都一样，
这种对称性会导致它们等价于一个神经元。
所以我们使用随机的初始 weights。

> This is known as _breaking the symmetry_ between neurons.

取随机数的时候，均值是 0.0，方差是 2/n，
其中 n 是一个 layer 的输入

> **The Rule of Layer Initialization**
>        (Initial Version)
>
> The bias tensor-1 of a layer is initialized to contain
> only `0.0`. The weight tensor-2 of a layer is initialized
> to random scalars with a central value of `0.0` and a
> variance of `2/n` where `n` is the length of the input to
> the layer.

```meta-lisp
(define init-θ
  (lambda (shape-list)
    (list-map shape-list init-shape)))

(define init-shape
  (lambda (shape)
    (cond
      ((equal? (len shape) 1)
       (zero-tensor shape))
      ((equal? (len shape) 2)
       (random-tensor 0.0
         (÷ 2 (ref shape 1))
         shape)))))
```

`random-tensor` 要能生成符合正态分布的随机变量的函数。

用部分数据来训练，用另一部分数据来测试。

> On larger data sets, the general guideline is to use 20%
> of the data set for testing.  Since our data set here is
> quite small, we limit the test set to 10%.

```scheme
iris-test-xs
iris-test-ys
iris-train-xs
iris-train-ys
```

训练模型：

```scheme
(define iris-classifier
  (block-fn iris-network))

(define iris-θ-shapes
  (block-shape-list iris-network))

(define iris-θ
  (with-hypers
     ((revs 2000)
      (α 0.0002)
      (batch-size 8))
   (naked-gradient-descent
    (sampling-obj
     (l2-loss iris-classifier)
     iris-train-xs iris-train-ys)
    (init-θ iris-θ-shapes))))
```

> The function `iris-classifier`, together with `iris-θ`,
> form a _model_.

> A model is an approximation of an _idealized_ function
> represented by the data set. This idealized function
> yields, for every `x` in the `xs` of the data set, the
> corresponding `y` from `ys`, but also produces a `y` for
> any given `x`, even if it is not in `xs`.
>
> We refer to it as idealized because we assume its
> existence, but the evidence we have of this is only the
> data set itself.

「模型」（Model）拟合用语训练的数据的同时，
可以用来预测新数据。

同时需要强调「模型」只是根据数据集猜测出来的。

```meta-lisp
(define iris-model
  (lambda (t)
    ((iris-classifier t) iris-θ)))
```

抽出来一个 `model` 函数：

- 其实就是 meta-lisp 中的 `swap` 组合子。

```meta-lisp
(define model
  (lambda (target θ)
    (lambda (t)
      ((target t) θ))))

(define iris-model
  (model iris-classifier iris-θ))
```

# Interlude VI: How the Model Trains

> In this interlude, we learn how to determine if a given
> model is good enough.

这一章的标题中的 how 是判断是否 good enough 的意思，
而不是 how to 的意思。

对于 classifier 一类的模型来说：

> The ratio of the number of accurate classifications to the
> total number of test inputs we have is known as the
> _accuracy_ of the model.

```meta-lisp
(claim argmax-1 (-> tensor-t nat-t))

(define argmax-1
  (lambda (t)
    (let ((i (sub1 (tlen t))))
      (argmaxed t i i))))

(define argmaxed
  (lambda (t i a)
    (let ((a (next-a t i a)))
      (cond
        ((zero? i) a)
        (else (argmaxed t (sub1 i) a))))))

(define next-a
  (lambda (t i a)
    (cond
      ((> (tref t i) (tref t a)) i)
      (else a))))
```

`class=-1` 判断两个 one-hot encoding 的分类是否相等：

```meta-lisp
(claim class=-1 (-> tensor-t scalar-t))

(define class=-1
  (lambda (t u)
    (cond
      ((= (argmax-1 t) (argmax-1 u)) 1.0)
      (else 0.0))))

(define class= (ext2 class=-1 1 1))
```

这样计算 accuracy 就是：

```meta-lisp
(sum
  (class= iris-pred-ys iris-test-ys))
```

更一般的可以对任意 model 定义 `accuracy` 函数：

```meta-lisp
(define accuracy
  (lambda (a-model xs ys)
    (÷ (sum (class= (a-model xs) ys))
       (tlen xs))))
```

使用 `accuracy` 函数的例子：

```meta-lisp
(accuracy
  iris-model
  iris-test-xs
  iris-test-ys)
```

有了 accurate 判断之后，
就可以设计实验来选择合适的「超参数」。

> This way of testing different combinations for the best
> one is known as
>
>   _grid search_.

尽管这里把 `grid-search` 定义为了一个语法关键词：

```meta-lisp
(grid-search
     accurate-enough-iris-θ?
     ((rev 500 1000 2000 4000)
      (α 0.0001 0.0002 0.00025)
      (batch-size 4 8 16))
   (naked-gradient-descent
    (sampling-obj
     (l2-loss iris-classifier)
     iris-train-xs iris-train-ys)
    (init-θ iris-θ-shapes)))

(define accurate-enough-iris-θ?
  (lambda (θ)
    (=> (accuracy
          (model iris-classifier θ)
          iris-test-xs
          iris-test-ys)
      0.9)))
```

`grid-search` 返回 `#t` 或 `#f` 来代表搜索成功或失败，
如果返回 `#t`，当前超参数所保存的值，
就是所搜索到的结果。

# Interlude VII: Are Your Signals Crossed?

利用神经网络，来解码带有「噪声」的「信号」。

下面是对「信号」的简洁且精确的定义：

> A _signal_ is the variation of a physical quantity (here,
> its _voltage_) over time.
>
> It is an example of what is known as an _analog_ signal.
> This is also known as a _continuous_ signal.

为了用神经网络来解码「信号」，
「信号」需要别转化为 tensor。

考虑用光传递「莫尔斯码」，
假设光传感器的取值是 0 到 1，
假设我们一秒传递一个「信号」。

记录光传感器的电压随时间变化的函数，
1 秒被切成 16 份，从每一份的中间对电压值取样，
这样一个「信号」就是一个 tensor-1。

所谓「噪声」就是说取样的值不一定是理想的 0 或 1。

> Alice uses an _analog-to-digital converter_ to convert
> these electrical signals to tensors-1.

转化为 tensor 已经可以算式「数字化」了。
具体的转化方式这里并不讨论。

下面介绍与矩阵转置类似的辅助函数 `tensor-zip`：

```meta-lisp
(claim tensor-zip
  (forall* ((d nat-t)
            (n nat-t))
    (-> (tensor-t (@list d n))
        (tensor-t (@list n d)))))
```

> Here, `d` is referred to as the _depth_ of the signal-2.
>
> The depth of the signal-2 is the number of signals-1 that
> are used to construct it.

> **The Law of Zipped Signals**
>
> A signal-2 is formed by zipping signal-1s, and the
> signal-2 as well as its constituent signal-1s all have the
> same number of segments.

> In the signals we have seen so far, the signal begins at
> `0.0` and changes to `1.0` in the following segment. We
> refer to the first time we see this change in the signal
> as its _start_.
>
> Now we relax this assumption to make things more
> interesting. We'll assume that the start of the signal can
> occur anywhere in the tensor, as long as the complete
> signal is present within the 16-segment tensor.

由于信息开始的时间可能是任意的，
所以需要使用卷积来消除信号中开始时间的差异。

> This shifting the “start” of the signal is known as
> _translation_.

> Our loquacious learners’ receivers can decode messages by
> running these signals through a neural network.
>
> And this neural network must decode these signals even in
> the presence of _noise_ and _translation_.

# 14: It's Really Not That Convoluted

之前学习了 dense layer，
或者说 fully-connected layer，
这一章介绍一种新的 layer，
即 _correlation layer_。

> To decode Alice and Bob's messages, we need to now learn
> about _correlation_ between two 1-dimensional signals.

> Correlation is a way to detect the occurrence of a pattern
> anywhere within a signal.

> We detect a pattern by _scanning_ the signal from
> beginning to end and measuring the similarity between a
> portion of the source signal and the pattern.

假设有一个已知的较短的「模式信号」（pattern signal），
将它在需要被识别的「源信号」（source signal）上扫过（scan），
然后逐个度量当前信号和信号模式的「耦合程度」（correlation），
就能在源信号上找到最符合信号模式的位置。

度量「耦合程度」方式显然就是做点积。

可以想像，在带有卷积网络中，
开始的时候 pattern signal 是未知的，
需要在学习的过程中找到，因此它们是 parameters。

pattern single 也叫做 _filter_ 或者 _kernel_。
filter 扫过 source 的位置叫做 _overlap_，
对于某个 index `i` 可以说 _overlap at position `i`_。

> The result of the correlation function has “peaks” where
> the filter resembles, i.e., correlates with, the source.

注意，在 scan 的时候，
要用一半 pattern 从边界开始对比，
这样能够使得「结果信号」（result signal of correlation）
与 source signal 的长度相等，
也能够囊括边界上的 partial match。

> We refer to it as a signal because it now can be a source
> for more filters, allowing us to _cascade_ correlations on
> a series of different filters.
>
> This is useful in detecting complex patterns, i.e.,
> patterns built from other patterns as in frame 11.

深层的 filter 所代表的是前一层 pattern 的线性组合。

> **The Law of Correlation**
>   (Single Filter Version)
>
> The _correlation_ of a filter of length `m` with a source
> signal-1 of length `n`, where `m` is odd (given by `2p +
> 1`), is a signal-1 of length `n` obtained by _sliding_ the
> filter from overlap position `−p` to overlap position `n −
> p − 1`, where _each segment_ of the _result_ signal-1 is
> obtained by taking the _dot product_ of the _filter_ and
> the _overlap_ in the source at _each overlap position_.

在 CNN 中 filter 是可以被解释的，
但是重点在于我们学习得到 filter，
而不是自己定义。

> ... rather than _define_ the filters ourselves, we use
> neural networks to _learn_ the filters for us.

> **The Rule of Filters**
>
> Filters are tensor parameters in a `θ`.

> We consider filters to be parameters to a _correlation
> layer_ (i.e., a layer of neurons that uses the correlation
> operation) in the network, and we learn these filters by
> training the network on a data set where the `xs` are
> signals-1.
>
> These parameters are also known as _filter weights_.

> The `ys` are the corresponding letters encoded in a
> one-hot-like fashion from frame 253:12.

`xs` 是 source signal，
中间层神经网络的参数代表 filter，
输出 `ys` 是对 signal 分类的 one-hot encoding。

对于莫尔斯电码而言，编码 26 个英文字母即可。

> ... this neural network uses correlation functions to
> learn the different filters necessary to identify each
> letter.

对于 shape 为 `(list n)` 的 source signal 而言，
一个 shape 为 `(list m)` 的 filter，
处理得到的是 result signal `(list n)`。

多个 shape 相同的 filter 称为「滤波器组」（filter bank）。
长度为 `b` 的 bank shape 为 `(list b m)`，
可以返回 `(list b n)` 的 result，
转置可以得到的 `(list n b)` 长度又与 source 相同，
又可以被视为是 signal。

考虑多个卷积 layer 的复合：

- source signal -- `(list n d)` -- 其中 `d` 为 depth。
- filter bank -- `(list b m d)` -- 其中 `b` 为 bank 的长度。
- scanning -> `(list b n d)`
- sum -> `(list b n)`
- zip -> `(list n b)` -- 又回到了可以复合的状态。

> Now we have a way of accepting a signal-2 and producing a
> signal-2, and cascading this signal-2 within a layered
> neural network!

> **The Law of Correlation**
>    (Filter Bank Version)
>
> The _correlation_ of a filter bank of shape `(list b m d)`
> with a source signal-2 of shape `(list n d)` is a signal-2
> of shape `(list n b)` resulting from zipping the `b`
> signals-1 resulting from correlating the `b` filters-2 in
> the bank with the source.

下一章会用到 `correlate` 这个新的基本（primitive）函数，
上面的 "The Law of Correlation" 其实代表了这个函数的类型：

```meta-lisp
(claim correlate
  (forall* ((n nat-t)
            (d nat-t)
            (b nat-t)
            (m nat-t))
    (-> (tensor-t (@list n d))
        (tensor-t (@list b m d))
        (tensor-t (@list n b)))))
```

这个函数的定义可能太复杂了，
这一章只是说明了这个函数的行为，
以及定义它的思路，
而没有给出具体定义。

# 15: …But It Is Correlated!

这两章的标题很棒。

> It's Really Not That Convoluted.
> But It Is Correlated!

在数学中计算卷积（记为 `**`）的时候，
其中 `g(y)` 函数的要反转为 `g(x − y)`：

```
(f ** g) (x) = ∫ f(y) * g(x − y) dy
```

在机器学习的应用中，不必反转，
所以说不是 convoluted 而是 correlated。

> Since filters are learned during training of the network,
> it does not matter if we mirror them or not -- they are
> learned in the appropriate direction. So we can avoid the
> mirroring, leaving just the correlation.

下面定义 `corr` 函数：

- 与 `linear` 的定义类似，
  只是 `dot-product-2-1` 换成了 `correlation`。

```meta-lisp
(define corr
  (lambda (t)
    (lambda (θ)
      (+ (correlate (ref θ 0) t)
         (ref θ 1)))))
```

其中：

- `t` 是 signal-2。
- `(ref θ 0)` 是 filter bank。
- `(ref θ 1)` 每个 bank 中的 filter 都有一个 bias。

> `(ref θ 1)` is known as the bias parameter, which is a
> tensor-1 that contains one scalar for each filter in the
> bank.

> The shape of `(ref θ 0)` is `(list b m d)` where
>
>   `b` is the number of filters
>   `m` is the width of each filter
>   `d` is the depth of the incoming signal

```meta-lisp
(claim corr
  (forall* ((n nat-t)
            (d nat-t)
            (b nat-t)
            (m nat-t))
    (-> (tensor-t (@list n d))
        (tuple-t
          (tensor-t (@list b m d))
          (tensor-t (@list b)))
        (tensor-t (@list n b)))))
```

> ... we combine `corr` and `rectify` similarly to how we
> combined `linear` and `rectify` to get the function `relu`
> in frame 198:17

> We are now ready to define a correlation unit `recu` like
> `relu` that we use for dense layers.
>
> This function is also known as `conv`, or `conv1D`, in
> other neural network systems. Here, however, we use the
> name `recu` to emphasize its similarity with `relu`.
>
> It stands for _rectifying correlational unit_.

```meta-lisp
(define recu
  (lambda (t)
    (lambda (θ)
      (rectify ((corrs θ) t)))))
```

`recu` 的类型和 `corr` 一样。

> Now define `recu-block`, which defines a single `recu`
> layer, given `b`, `m`, and `d` as arguments.

```meta-lisp
(define recu-block
  (lambda (b m d)
    (block recu
      (@list
        (@list b m d)
        (@list b)))))
```

> Networks that use correlation have a special name. They
> are known as _Convolutional Neural Networks_ or CNNs.

下面设计识别「莫尔斯吗」的 CNN。

首先从输出开始。
输出的 shape 是 `(list 26)`，
是 26 个英文字母的 one-hot encoding。

> Let us use that as a design guideline, and propose that
> our output `recu` layer should have 26 filters, one for
> each letter we want to detect.

如此一来 `recu` layer 的输出 shape 是 `(list 16 26)`。

别忘了，这里的 16 segments，
来自 "Interlude VII: Are Your Signals Crossed?" 中，
所描述的获得数字化信号的方法：

> We break up a 1-second period into 16 segments and then
> assign a scalar to each of those 16 segments, to obtain a
> tensor1 corresponding to a single letter in the message.

segment 是 time segment，
而我们想要识别的「信号」可能出现在任何时间，
所以为了从 shape 为 `(list 16 26)` 的 signal-2，
得到 one-hot encoding 的 tensor-1，
我们直接把 16 个 segments 加起来。

> Let's define `sum-2`, which adds all the tensors-1 in a
> tensor-2 together

```meta-lisp
(claim sum-2
  (forall* ((n nat-t)
            (b nat-t))
    (-> (tensor-t (@list n b))
        (tensor-t (@list b)))))
```

> Now we extend this function

```meta-lisp
(define sum-cols (ext1 sum-2 2))
```

> We convert the sum to an _average_ first, by dividing it
> with the number of segments. This is known as _global
> average pooling_.

下面定义 `signal-avg` 作为 output layer：

```meta-lisp
(define signal-avg
  (lambda (t)
    (lambda (θ)
      (÷ (sum-cols t)
         (ref (list-drop (shape t) (- (rank t) 2)) 0)))))

(claim signal-avg
  (forall* ((n nat-t)
            (b nat-t))
    (-> (tensor-t (@list n b))
        (tuple-t (@list))
        (tensor-t (@list b)))))

(define signal-avg-block
  (block signal-avg
    (@list)))
```

凭借「猜测」做模型设计：

> Let's go with 8 layers.
>
> We expect the earlier layers in the network to detect
> patterns that are simple. For example, these could be
> features like rising edges and falling edges of the
> signal.
>
> Let's give those simple patterns two layers.
>
> The next two layers would match groups of these features
> into features like dots, dashes and spaces.
>
> The following four layers then detect various groups of
> those features.

定义 _fully convolutional network_ `fcn-block`，
一次构造两层 `recu-block` 的同时，
可以讨论一下 `recu-block` 之间的复合规则：

```meta-lisp
(define fcn-block
  (lambda (b m d)
    (stack-blocks
      (recu-block b m d)
      (recu-block b m b))))
```

为了理解 `recu-block` 之间的复合规则，
首先回顾 `recu` 的类型：

```meta-lisp
(claim recu
  (forall* ((n nat-t)
            (d nat-t)
            (b nat-t)
            (m nat-t))
    (-> (tensor-t (@list n d))
        (tuple-t
          (tensor-t (@list b m d))
          (tensor-t (@list b)))
        (tensor-t (@list n b)))))
```

可以看到，一个 `(recu-block b m d)`
把 `(@list n d)` 转化为 `(@list n b)`。

所以下面两个 `recu-block` 的效果是：

- `(@list n d)` -> `(@list n b)`
- `(@list n b)` -> `(@list n b)`

```meta-lisp
(recu-block b m d)
(recu-block b m b)
```

如此定义的 `fcn-block` 的复合规则与 `recu-block` 相同。

最终定义 `morse-fcn`：

```meta-lisp
(define morse-fcn
  (stack-blocks
    (@list
      (fcn-block 4 3 1)
      (fcn-block 8 3 4)
      (fcn-block 16 3 8)
      (fcn-block 26 3 16)
      signal-avg-block)))
```

为了训练这个模型，还需要初始化参数。
更新之前定义的 `init-shape`，
来支持 `shape` 长度为 3 的情况。

> According to the Rule of Layer Initialization on page 262,
> the variance argument to `random-tensor` is given by the
> formula `2/n`, where `n` is the length of the input
> tensor-1 of that layer.

> The real intent behind it, though, is that `n` is the
> number of scalars from the input that are multiplied by
> weights in the layer to produce a single scalar. This is
> known as
>
>   fan-in
>
> Dense layers are built using `*-2-1` and `sum`, so the
> fan-in is the length of the input tensor-1.

> We use `correlate` for `recu` layers.
>
> In order to produce a single scalar in the output,
> `correlate` uses only

>   `m × d`
>
> scalars, because the overlap with any given filter is `m`
> segments long, and we sum the dot products at each of
> those segments in the overlap. Each of those dot products
> uses `d` scalars from the input.

```meta-lisp
(define init-shape
  (lambda (shape)
    (cond
      ((equal? (len shape) 1)
       (zero-tensor shape))
      ((equal? (len shape) 2)
       (random-tensor 0.0
         (÷ 2 (ref shape 1))
         shape))
      ((equal? (len shape) 3)
       (random-tensor 0.0
         (÷ 2 (* (ref shape 1) (ref shape 2)))
         shape)))))
```

关于训练之前对数据的「前处理」：

> Sometimes it helps the training process if the data set is
> transformed so that it makes the design of our network
> easier. We call this _preprocessing_.

我们需要的第一个简单的「前处理」，
是把 signal-1 `(list 16)`，
转化为 signal-2 `(list 16 1)`。

由于 signal 的通常取值是接近下界 `0.0` 或接近上界 `1.0` 的，
输入中非常接近 `0.0` 的数值总是会带来问题，
因为这些值会削弱层中任何权重的作用。

所以我们需要另外一个「前处理」，
把区间为 `(0.0, 1.0)` 的数据，
转化到区间 `(-0.5, 0.5)`，
这样大部分数据就不接近 `0.0` 了。

> Let us define a training function to train a network for
> classifying Morse code signals

```meta-lisp
(define train-morse
  (lambda (network)
    (with-hypers
        ((α 0.0005)
         (revs 20000)
         (batch-size 8)
         (μ 0.9)
         (β 0.999))
      (trained-morse
        (block-fn network)
        (block-shape-list network)))))
```

> Here we provide the values for the hyperparameters and
> then use a helper function `trained-morse` to produce a
> model from a given network.

> Here is the definition of `trained-morse`. It accepts a
> network function `classifier` and a shape list `θ-shapes`
> and produces a model using `classifier` and a trained `θ`

```meta-lisp
(define trained-morse
  (lambda (classifier θ-shapes)
    (model classifier
      (adam-gradient-descent
        (sampling-obj
          (l2-loss classifier)
          morse-train-xs
          morse-train-ys)
        (init-θ θ-shapes)))))
```

测试：

```meta-lisp
(accuracy
  (train-morse morse-fcn)
  morse-test-xs morse-test-ys)
```

下面是一个模型的优化技巧：

> _Skip_ connections add the input signal of a block to the
> output of the block itself.
>
> As described in frame 259:43, in very deep networks, as a
> scalar from the input of a network moves through layers,
> each layer affects the influence of that scalar on the
> output.
>
> Even when the network is carefully initialized, and
> training proceeds as expected, some weights still become
> very small and suppress the scalars in the input.
>
> Adding the input back to the output restores the effect of
> those scalars, allowing those scalars to have more of an
> effect on the layers that come after.
>
> This improves the training of the network and makes it
> more effective at what it is supposed to do.

> Let's begin by defining a function `skip` which accepts a
> block function `f`, and adds its input to its output

```meta-lisp
(define skip
  (lambda (f)
    (lambda (t)
      (lambda (θ)
        (+ ((f t) θ)
           t)))))
```

上面的定义是最朴素的想法，
但是这样的定义显然不成立，
因为输入的 shape 是 `(list n d)`，
输出的 shape 是 `(list n b)`。

一个思路是先把输入的 shape `(list n d)`
转化为 `(list n b)`。

> Here is the definition of `skip`, which now accepts a
> second argument `j`, the number of parameters from `θ`
> consumed by `f`

```meta-lisp
(define skip
  (lambda (f j)
    (lambda (t)
      (lambda (θ)
        (+ ((f t) θ)
           (correlate (ref θ j) t))))))
```

假设这里的 `(ref θ j)` 的 shape 是 `(list b 1 d)`。
参数 `j` 的意思是 `f` 取 `j` 个参数，
`correlate` 取第 `j + 1` 个参数。

> **The Law of Skip Connections**
>
> A skip connection for a block with an input of depth `d`
> and an output of depth `b` requires a bank
> of shape `(list b 1 d)` in `θ`.

> Here is `skip-block`, that accepts a block `ba`, the depth
> of the input `d` and the depth of the output `b`. It
> returns a new block with a skip connection around block

```meta-lisp
(define skip-block
  (lambda (ba d b)
    (let ((shape-list (block-shape-list ba)))
      (block
        (skip (block-fn ba) (len shape-list))
        (append
          shape-list
          (list
            (list b 1 d)))))))
```

> We now define `residual-block`

```meta-lisp
(define residual-block
  (lambda (b m d)
    (skip-block
      (fcn-block b m d)
      d b)))
```

> Skip connections are sometimes known as _residual_
> connections.

优化后的模型为：

```meta-lisp
(define morse-residual
  (stack-blocks
    (list
      (residual-block 4 3 1)
      (residual-block 8 3 4)
      (residual-block 16 3 8)
      (residual-block 26 3 16)
      signal-avg-block)))
```

测试：

```meta-lisp
(accuracy
  (train-morse morse-residual)
  morse-test-xs morse-test-ys)
```

> That little piece of magic brings us to the end of our
> straight line to deep learning.

> But lines have no ends!

# Epilogue - We've Only Just Begun

## 1 Mathematical foundations

The most relevant mathematical fields:

- Linear Algebra
- Probability and Statistics
- Vector Calculus

> Books like _Deep Learning_ [1] provide a very condensed
> presentation of the necessary mathematics, but assume a
> certain level of mathematical maturity. To develop this
> maturity, books such as _Coding the Matrix_ [2] (for
> Linear Algebra) and _Bayesian Statistics the Fun Way_ [3]
> (for Probability Theory) are good for learning these
> subjects from first principles.

这里的引用是：

[^1]: I. Goodfellow, Y. Bengio, and A. Courville, Deep Learning. MIT Press, 2016.

[^2]: P. N. Klein, Coding the Matrix: Linear Algebra Through Applications to Computer Science. Newtonian Press, 2013.

[^3]: W. Kurt, Bayesian Statistics the Fun Way. No Starch Press, Inc., 2019.

## 2 Data-generating distributions

> Data sets are a curious entity. They appear like there's
> nothing particularly interesting about them. They just
> contain a large number of points. But in reality, data
> sets provide us with a sampling of the outputs of a
> _data-generating process_.

> These data-generating processes can be understood in
> probabilistic terms. We associate them with an ideal
> _probability distribution_, which maps each point being
> generated by the process to the probability of its
> occurrence. We call this the _data generating
> distribution_.

对于分类问题，我们经常用 one-hot encoding 做为模型的输出，
返回的 tensor 中每一个 scalar 都是一个概率。

这个概率可以被理解为「条件概率」：
输出的 one-hot encoding tensor `p` 中，
index 为 `k` 位置的元素 `p[k]`，
就是对于给定的输入 `x`，
输出 `y` 被分类为 `k` 的概率：

```
p[k] = P(Y = k | X = x)
```

整个 one-hot encoding 记录的是，
一个类别随机变量的多个互斥取值的概率。

分类问题学习到的函数是 `P(Y | X)`，
所研究的数据集是联合分布 `P(X, Y)` 的有限采样：

```
P(X, Y) = P(X) * P(Y | X)
```

所谓「随机变量」，
可以理解为是一个生成机制所产生的无穷序列，
当然，这里序列的元素是 tensor。

无论什么模型，数据都可以看作从某个数据生成分布中采样：

```
(X, Y) ∼ P(X, Y)
```

我们目前所接触到的两类模型的概率论解释：

- 分类模型：`Y` 是离散类别随机变量，
  模型输出 `P(Y = k | X = x)`，即概率向量。

- 回归模型：`Y` 是连续随机变量，如房价、温度。
  模型可以输出条件均值 `f(x) = E[Y | X = x]`。
  比如 `line` 函数作为模型，
  就可以理解为所返回的是均值。

> The process of learning the `θ` of a neural network
> constructs an internal approximation of this data
> generating distribution, and applies it to the specific
> task at hand.

学习模型参数的过程是「归纳推理」，
而从数据集猜测其生成模型是「溯因推理」。

## 3 Tasks

> Deep learning is all about doing interesting things. The
> cognoscenti have given a somewhat boring name to these
> interesting things. They call them _tasks_.

给机器学习所能处理的问题简单分类：

- Regression（通过函数拟合来做预测）
- Classification（比如鸢尾花的分类）
- Translation（比如语言之间的翻译）
  - Style Transfer（比如从照片生成梵高风格的油画）
- Generation（比如 ChatGPT，生成图片，自动谱曲，等等）

> Neural networks are always designed for a specific task
> that drives the choice of underlying functions and
> structures. Here we discuss some of the ideas that
> influence the design space.

## 4 Other loss functions

> One popular loss function for classification tasks is
> _cross-entropy_ loss. This loss function has two
> interesting properties. The first is that each tensor-1
> argument must sum up to 1.0, and the second is that each
> element in the tensors-1 represents probabilities for the
> corresponding class and thus must lie between 0.0 and
> 1.0. This loss is defined as follows

```meta-lisp
(define cross-entropy
  (lambda (target num-classes)
    (lambda (xs ys)
      (lambda (θ)
        (let ((pred-ys ((target xs) θ)))
          (* -1
            (÷ (dot-product ys (log pred-ys))
               num-classes)))))))
```

> Cross-entropy loss is usually used in conjunction with a
> _softmax_ decider (we'll see this one soon). In
> combination, these two functions enable training a network
> with more accuracy and using fewer revisions.

> This function [l1-loss] can be used when we don't want
> outliers in the dataset to disproportionately influence
> the loss.

```meta-lisp
(define l1-loss
  (lambda (xs ys)
    (lambda (θ)
      (let ((predicted-ys ((line xs) θ)))
        (sum
         (abs
          (sub ys predicted-ys)))))))
```

## 5 More deciders

> The only decider in previous chapters is _rectify_. While
> it has a number of very useful properties and is extremely
> simple, _rectify_ is a rather recent development. Earlier
> neural networks relied on nonlinear functions, for
> example, the _logistic sigmoid_ and the hyperbolic _tanh_.

> Variations on rectify include a _leaky rectify_ [5] that
> uses a small non-zero slope for inputs that are less than
> 0.0. We can define it like this

```meta-lisp
(define leaky-rectify
  (lambda (m)
    (lambda (x)
      (cond
        ((< x 0) (* m x))
        (else x)))))
```

> The main benefit of a leaky rectify is that it allows for
> a small amount of negative gradient to pass through when
> gradients are calculated. This is useful in deep networks
> as it speeds up training, and avoids some pathological
> conditions that _rectify_ can sometimes cause in large
> networks. In this definition, the value for `m` must be
> provided as an argument, but other variations exist where
> `m` becomes part of the `θ` and thus can be learned [6].

> This function [softmax] always produces a tensor-1 that
> meets the criterion of a probability distribution -- each
> element in it is between 0.0 and 1.0, and the elements sum
> to 1.0. Because of this property, a `softmax` decider is
> used in conjunction with the `ross-entropy` loss function
> (which expects a probability distribution), making it
> ideal for the last layer of a classifier neural network.

## 6 Higher-dimensional signals

一维的 signal 包括：

- sounds
- seismic（地震的） vibrations
- variability of temperature

高维的 signal 包括：

- images
- videos

> Higher-dimensional signals give rise to networks that have
> much larger `θ`s since we're now dealing with a much larger
> amount of data. It is not uncommon to see `θ`s containing
> hundreds of millions of scalar parameters in them.

> Examples of these networks that make for
> extremely interesting architectural explorations:

- AlexNet [^7]
- ResNet [^8]
- VGG [^9]

## 7 Natural language systems

> Text-based tasks such as translation and text
> classification require the processing of natural
> languages. A neural network designed for natural language
> processing usually relies on very specific layer
> structures that allow the network to learn the
> relationship between words in different parts of a piece
> of text.

> These networks can learn how ideas are threaded through a
> sequence of sentences and reproduce them as necessary in
> tasks like translation and summarization. Networks such as
> GPT-3 [^10] carry billions of scalars in their θs and are
> able to handle very complex tasks.

> There are two main kinds of architectures used for text
> processing.  There is a _recurrent_ neural network
> architecture that uses an output associated with a prior
> token for processing a future token.  This allows the
> network to develop information about the context in which
> a given token appears.

> Recurrent networks are rapidly being replaced by a newer
> form of network based on the idea of _attention_
> [^11]. The difference in attention-based networks is that
> they work on whole sequences rather than one token at a
> time. They include a processing block known as a
> _transformer_ that uses attention to provide a mechanism
> with which the network can learn how each token in the
> input sequence influences other tokens.

## 8 Generative networks

有两种主要的 generative network architectures：

- variational autoencoder [^12]
- generative adversarial network, or GAN [^13]

variational autoencoder 有 encoder 和 decoder 两部分：

- encoder 压缩数据成 code，
- decoder 可以反过来把随机的 code
  还原成类似原数据的数据。

generative adversarial network 也有两部分：

- generator -- 把随机数变为带有想要属性的数据，
- discriminator -- 用来筛选所生成的数据。

> The clever bit about GANs is that their training is
> designed in a way that both penalizes the discriminator if
> it is wrong in making a judgment and penalizes the
> generator if it generates the wrong kind of output.

generative adversarial network（生成对抗网络），
中的 adversarial（对抗） 就在于此。

> Training the discriminator and generator together ensures
> that the generator learns how to produce samples that the
> discriminator will accept and the discriminator learns to
> accept only samples that satisfy the application
> requirements.

## 9 Practical things

> One of the most important elements of the design of a
> neural network is its _capacity_, which can roughly be
> thought of as the number of scalars in its `θ`.

> If the network has too few, then it won't learn enough
> about the training set, a condition known as
> _underfitting_.  If it has too many, then it will learn to
> be very specific to the training set, a condition known as
> _overfitting_.

> Even if a network has the appropriate capacity, training
> it with too few revs can lead to underfitting, while
> training it with too many can lead to overfitting.

> Either underfitting or overfitting or both might cause the
> network to not perform optimally. The network will fail to
> _generalize_ to points that lie outside the training
> set. Selecting networks with the right capacity and
> choosing the hyperparameters carefully is a very critical
> part of the network training process.

实用的技巧：

> First, it always helps to properly track the metrics of a
> network as it trains.  Tracking the training loss, i.e.,
> the value produced by the loss function at each of the
> revs, helps follow how well the network is training.

设计结构化的 log 来记录实验过程。

> Second, using a proper validation set to track the
> relevant performance metric associated with the network
> (such as accuracy of predictions) helps determine if the
> training is proceeding correctly.

比如之前用到的 grid-search。

> Third, techniques like _regularization_ are used to manage
> the effectiveness of training. Regularization is the name
> given to a technique of adding an additional term to the
> loss function that influences the direction the gradient
> descent takes. See Good-fellow et al. [^1] for examples of
> regularization.  This helps train the network without
> under- or over-training it, which improves the overall
> performance of the network for its designated task.

> Fourth, initialization of weights is a significant part of
> training. He et al. [^6] proposed the initialization
> scheme used in this book. This scheme is useful with
> rectifier-based networks.  Other schemes such as the one
> proposed by Glorot et al. [^14] help with other types of
> networks.

## 10 Onwards, little learners!

> This epilogue is a whirlwind tour of the topics and
> sources for curious readers to pursue. With the
> understanding of neural networks gained from this book, we
> hope these topics are less formidable than they would
> otherwise have been.

> À bientôt

# Appendix A: Ghost in the Machine

> This is a superset of what is traditionally known in the
> history of neural networks as _back propagation_. The back
> propagation algorithm is an instance of _reverse mode_
> automatic differentiation, which is what we describe here.

> Symbols like ∇, σ, ρ, κ can be typed in directly as
> unicode symbols, or they can be spelled out with English
> letters (e.g. nabla, sigma, rho, kappa).

> The rest of this appendix is in the frame format, but the
> style is not the same. Instead of the familiar
> question/answer style, it is more a comic-book style. It
> should be read one frame at a time, from left to right
> within a frame.

尽管不用问答风格了，
还是保留了 frame，
可能是为了方便引用。

## 旧笔记

介绍了利用 Dual Number 进行自动微分的方法，
不用对函数复合而成的表达式做符号处理，
只需要扩展 Number 的定义，
并且再扩展 primitive function，
不需要改变 compound function 的定义，
就能完成自动微分。

据说这个方法是 Clifford 发明的，
Sussman 在讲经典力学的 Scheme 书中也用了这种方法。

在无类型语言中，可以自由地扩展 primitive function。
在带有类型检查的语言中，可以通过写解释器来跳过类型系统的限制。

注意，不用修改已有的定义就能做扩展，
也是 sussman 实现 propagator 时用的技巧。

## 问题：如何在 C 中实现

是这里的方法是基于 closure 的，
如何把这里的方法改为可以用 C 实现？

正如在学习 the reasoned schemer 时，
我能够把大量使用 macro 和 closure 技巧的代码风格，
改为显示的「树搜索」。

现在又遇到这种风格转换问题了，
也就是将代码变朴素，
依赖更少的高级语言特性。

## 1 Prologue

> This is the definition of `∇`

```meta-lisp
(define ∇
  (lambda (f θ)
    (let ((wrt (map* dual* θ)))
      (∇-once (f wrt) wrt))))
```

> Flummoxed? Fear not.

> The goal of this appendix is to fully explain what this
> definition is about.

## 2 Of gradients and things

对 gradient 的简洁清晰的定义：

> Gradients are _rates of change_ of the result of a
> function with respect to the arguments of the function.

> To understand what the gradient of `f` is, we begin with
> the method we used in frame 65:30. We invoke `f` on an
> argument just a little different from `a`, adjusted by a
> value `Δa` that can be made arbitrarily small

```
Δf[a] = f(a + Δa) - f(a)
```

在书中，这里的 `Δf[a]` 是用下标表示的 `Δfₐ`，
它不能被理解为是一个函数 `Δf` 作用于参数 `a`，
只能被理解为是 `f(a + Δa) - f(a)` 的一种缩写记号。

真正可以被理解为高阶函数的是导数，而不是微分：

- 设 `'` 和 `d` 为 derivative。

```
f(a + da) = f(a) + f'(a) * da
f(a + da) = f(a) + d(f)(a) * da
```

> The gradient of `f` with respect to `a` is the rate of
> change in the result of `(f a)` with respect to the change
> in `a`. This makes it the ratio

```
Δf[a] / Δa
```

> This ratio can be extended to functions of more than one
> argument such that each argument is treated
> independently. Let's say `g` takes two scalar arguments,
> and we invoke it on `a` and `b`.

```
g(a + da, b) = g(a, b) + ∂1(g)(a, b) * da
g(a, b + db) = g(a, b) + ∂2(g)(a, b) * db
```

> Any function that accepts tensors and returns a scalar
> (such as a loss function) is treated in the same way as a
> multi-argument function.

注意，要求函数返回的必须是 scalar，
只有 scalar 作为 result 才能用 ratio 来代表 rate of changes。

> Each scalar `s` within the argument tensors is adjusted by
> `Δs`, and the change in the result scalar is observed.

> Instead of packing the gradients into a list as we did for
> `g` in frame 5, we define the gradient to be a tensor of
> the same shape as the argument, but with the _gradient_
> values substituting the scalars in that argument.

> A function that accepts lists (of tensors, or of nested
> lists) is treated similarly, so that the gradient with
> respect to the list argument is a list with the same
> structure, but with scalar gradients in the places where
> the list argument has scalars.

> In other words, for a function that produces a scalar, its
> gradient with respect to a list or tensor argument has the
> same structure as that argument, but any scalar in the
> argument is substituted by the corresponding gradient with
> respect to that scalar.

## 3 Primitives, compositions, and chains

> We have been abstract about gradients, writing them simply
> as a ratio of two abstract quantities. For primitives like
> addition and multiplication of scalars (and many others),
> however, the ratios can be reduced to a fixed formula.
>
> This is what differential calculus is all about.

对于「基本函数」，首先根据定义算出它们的「梯度函数」，
当基本函数相互复合而形成「复合函数」时，
复合函数的梯度函数，
将由基本函数的梯度函数根据「链式法则」推演出来，
而不必重新根据定义来计算复合函数的梯度函数。

> In other words, we never really need to explicitly find
> the ratios of the change in results to the change in
> arguments.

「链式法则」的证明：

```
g(a + da) = g(a) + g'(a) * da
f(b + db) = f(b) + f'(b) * db
------
f(g(a + da))
= f(g(a) + g'(a) * da)
= f(b + db) // 令 b = g(a), db = g'(a) * da
= f(b) + f'(b) * db
= f(g(a)) + f'(g(a)) * g'(a) * da
```

对于多元函数：

```
f(x + dx, y) = f(x, y) + ∂1(f)(x, y) * dx
f(x, y + dy) = f(x, y) + ∂2(f)(x, y) * dy
---
f(x + dx, y + dy)
= f(x + dx, y) + ∂2(f)(x + dx, y) * dy
= f(x, y) + ∂1(f)(x, y) * dx
          + ∂2(f)(x + dx, y) * dy
= f(x, y) + ∂1(f)(x, y) * dx
          + ∂2(f)(x, y) * dy
          + ∂1(∂2(f))(x, y) * dx * dy
= f(x, y) + ∂1(f)(x, y) * dx
          + ∂2(f)(x, y) * dy
```

## 笔记：reverse mode vs forward mode

我没有理解为什么 reverse mode 比 forward mode 更节省计算。

我的理解是，对于一个复合函数：

```
z(x, y) := f(g(x, y), y)
```

假设我们画出函数复合结构所构成的 tree，
为了计算 `∂1(z)(x, y)` 与 `∂2(z)(x, y)`，
我们首先计算 `f(g(x, y), y)`，
并记录中间节点比如 `g(x, y)` 的值，
然后本质上都是计算：

```
∂1(z)(x, y) = ∂1(f)(g(x, y), y) * ∂1(g)(x, y)
∂2(z)(x, y) = ∂1(f)(g(x, y), y) * ∂2(g)(x, y)
            + ∂2(f)(g(x, y), y)
```

reverse mode 和 forward mode 有什么本质区别？

两种方式都是在计算同一个东西：
对每个输入，把所有从该输入到输出的路径上的局部偏导相乘，
再把各条路径的乘积相加。
区别只是按什么方向做这个求和，
以及中间结果放在哪里复用。

计算的方向是输入到输出，
边代表依赖关系，所以也是从输入到输出。
输入是上游，输出是下游。

Forward mode：按输入分组，从源往汇走。
对某个输入，从它出发向输出方向推进。
每到一个节点，
就把「从这个输入到该节点的所有路径乘积和」保存下来；
遇到汇合，先把不同上游来的路径乘积相加，再继续往下游走。
这个保存值会被该节点的所有下游边复用。
若同时求全部输入，
每个节点就要为每个输入各保存一份这样的路径和，
但边上的局部偏导仍然只算一次、供所有输入共用。

Reverse mode：按输出分组，从汇往源走。
从唯一的输出出发反向推进。
每到一个节点，
就把「从这个节点到输出的所有路径乘积和」保存下来；
遇到分叉，就把不同下游来的贡献相加，再继续往上游走。
这个保存值会被该节点的所有上游边复用。
因为输出只有一个，
每个节点通常只需保存一份，
不随输入个数增加。

输入多、输出少时 reverse 的中间保存量少；
输入少、输出多时 forward 更省。

## 笔记：逻辑的语法本质

上一节所提到了「微分学的本质」：

> This is what differential calculus is all about.

其实说的是「导函数」公式的计算方式。
这与类型论中「逻辑的语法本质」类似。
另外「定积分」公式的计算方式也是类似。

它们都是研究两层元素，以及两种「组合」之间的关系。
只不过逻辑中的「推演规则」用「断言」和逻辑变量来描述关系，
而「链式法则」一般用「边界算子」之间的等式来描述关系。

下面对比「导函数」与「逻辑推演规则」这两组例子。

蕴含式消去，推演规则：

```
f: (-> A B)
a: A
------
(f a): B
```

蕴含式消去，边界算子：

- 类似于把逻辑式的推演规则，
  转化为具有单值性的函数与类型检查算法。

- 对比逻辑式的推演规则，
  可以发现逻辑式需要更多「模式变量」，
  即用于模式匹配的「逻辑变量」。

```
(∂ f)
(∂ a)
------
(∂ (f a)) =
(begin
  (assert (= (dom (∂ f)) (∂ a)))
  (cod (∂ f)))
```

链式法则，边界算子：

- `*` 是函数逐点相乘。

```
(∂ f)
(∂ g)
------
(∂ (∘ f g))
= (lambda (x) ((∂ f) (g x)) ((∂ g) x))
= (* (∘ (∂ f) g) (∂ g))
```

链式法则，推演规则：

```
f: A
g: B
------
(∘ f g): (* (∘ A g) B)
```

## 4 The representation of scalars

> Our automatic differentiation happens at run time. We do
> not attempt to translate functions into their equivalent
> differentiated forms. Instead, we evaluate the result of a
> function for given arguments, and then determine the
> gradient of that result with respect to those arguments.

自动微分，并不是符号微分。

> This means that numerical primitives, such as addition and
> multiplication, _not only_ determine their numerical
> results, they _also_ organize the chain so that gradients
> can be determined whenever asked for.

TODO

## 笔记：Clifford 对偶数

Clifford 的对偶数是 `a + bε`，
其中 `ε * ε = 0`，
`ε` 的这个性质与无穷小类似，
并且会在计算中自动忽略高次项。

这样一来，计算函数 `f` 在某一点 `a` 的值 `f(a)` 时，
就会自动计算出来 `f` 在这一点的导数 `f'(a)`：

```
f(a + ε) = f(a) + f'(a) * ε
```

这种计算导数的方式等价于「前项传播」。

对于多元函数 `f(x, y)` 如果使用同一个 `ε`，
计算的结果只是沿着某个方向 `(v1, v2)` 的方向导数 `∇f ⋅ v`：

```
f(a + v1 * ε, b + v2 * ε)
= f(a, b) + ∂1(f)(a, b) * v1 * ε
          + ∂2(f)(a, b) * v2 * ε
= f(a, b) + ∇f(a, b) ⋅ v * ε
```

如果想要计算完整的梯度 `∇f`，
可以对 n 元函数计算 n 次偏导数。

如果想要一次计算出来所有偏导数，
可以考虑「对偶数」到多元的推广，
也就是「多元一阶截断代数」：
`R[ε1, ..., εn]/(εi * εj)`，
其中所有二次项都为零 `εi * εi = 0` 且 `εi * εj = 0`。

例如：

- 设向量 `ε = (ε1, ε2)`。
- 可以看出这次计算中，
  偏导数被分量 `ε1` 与 `ε2` 分开了，
  不会像之前一样融合。

```
f(a + ε1, b + ε2)
= f(a, b) + ∂1(f)(a, b) * ε1
          + ∂2(f)(a, b) * ε2
= f(a, b) + ∇f(a, b) ⋅ ε
```

但是注意，这个「多元一阶截断代数」中的元素，
被表示为 n + 1 个元素的数组，
所以在一次（或者说一趟）计算中，
每一步的复杂度增加了，
整体复杂度并没有减少。

## 笔记：从代数结构来理解「对偶数」

从代数结构来理解，对偶数所形成的代数是，
系数为 `R` 的多项式环 `R[ε]`，
商掉一个理想 `ε * ε` 生成的理想 `(ε * ε)`，
也就是 `R[ε]/(ε * ε)`。

最典型的环是「整数环」与「多项式环」，
商环中的计算，就是整数环上同余计算的扩展，
显然针对多项式环也可以进行同余计算。

```
f(a + ε)
= f(a) + f'(a) * ε + 1/2 * f''(a) * ε * ε + ...
= f(a) + f'(a) * ε  mod (ε * ε)
```

又比如：

```
(a + b * ε) * (c + d * ε)
= a * c + (a * d + b * c) * ε + b * d * ε * ε
= a * c + (a * d + b * c) * ε  mod (ε * ε)
```

## 笔记：环的理想与同态定理

所谓「理想」是：
「可以整体声明为零、且不会破坏乘法运算」的元素集合。
​理想是「环同态」的核，同态中某些元素被「压成零」，
理想表面上的「吸收」性质，来源于「环同态」的单值性。

引入理想这个概念，
就可以把「零乘以任何数都得零」推广到一般的商环，
从而进行同余计算。

每个抽象的代数结构都有「同态定理」，
都是说「同态」总是与「商结构」对应。

「商结构」可以看成是给「同态」提供了一种新的计算方式：
先在定义域中利用商结构化简，
然后再做同态映射，结果不变。

TODO 如何理解「模」，
模是环上的向量空间，
域上的模就是向量空间；
Z-模就是阿贝尔群。

TODO 如何理解「环代数」，
考虑「环代数」`η: R → A` 时，
要求 `η(R)` 落在 `A` 的中心是什么意思？

TODO 等价地，`A` 是一个 R-模，并带有双线性的结合乘法。
如何等价？

TODO 为什么不用环的语言，而要引入环代数的概念？

TODO 如何理解环可以看成 Z-代数，因为任意环
A 都有唯一环同态 `Z → A`。

## 笔记：Clifford 对偶数与符号微分

「自动微分」与「符号微分」不同。

「自动微分」只需要计算函数在某一点的导数，
可以通过扩展 value 类型，
并且实现作用于 value 的函数来实现。

而「符号微分」需要引入「形式变量」，
操作要实现为「表达式」而不能直接实现为函数，
具体的求值要通过额外的「解释器」来完成。

Clifford 对偶数也可用于符号微分，
只要增加形式变量与表达式即可。

在具体实现时，是把环的系数，从「实数」是改为「表达式」。
也就是说「变量」和「表达式」是取在对偶数的结构内部的。

注意，表达式的作为系数必须构成域，
此时我们考虑的表达式之间的等价关系，
必定是在表达式通过解释器解释后的结果之间的等价关系，
而不是表达式简单的语法上的等价。

TODO 为什么是表达式要取在系数上，而不是取在环的元素上？

TODO 这种把解释器的表达式，
理解为是代数结构的系数的方式，
我是第一次见到。
是否有相关的一般理论？
或者说，「表达式」的概念本身就来源于「代数」的概念，
因为其中的「变量」就是「代数」的核心。

# Appendix B: I Could Have Raced All Day

> “Little” books are all about packaging ideas neatly into
> little boxes. The automatic differentiation described in
> appendix A (referred to as System A) is a semantically
> correct package of ideas for all the programs in the
> core. Sometimes, however, neat little packages run into
> trouble with the messy realities of the world outside.

> With System A, for example, training networks like
> `morse-fcn` and `morse-residual` can become prohibitively
> time consuming. As we try running and training even larger
> models, it becomes necessary to vanquish these messy
> realities.

TODO

# References

[^1]: I. Goodfellow, Y. Bengio, and A. Courville, Deep Learning. MIT Press, 2016.

[^2]: P. N. Klein, Coding the Matrix: Linear Algebra Through Applications to Computer Science. Newtonian Press, 2013.

[^3]: W. Kurt, Bayesian Statistics the Fun Way. No Starch Press, Inc., 2019.

[^4]: L. Hui and M. Belkin, “Evaluation of neural architectures trained with square loss vs cross-entropy in classification tasks,” in 9th International Conference on Learning Representations, ICLR 2021, OpenReview.net, 2021.

[^5]: A. L. Maas, “Rectifier nonlinearities improve neural network acoustic models,” 2013.

[^6]: K. He, X. Zhang, S. Ren, and J. Sun, “Delving deep into rectifiers: Surpassing human-level performance on imagenet classification,” in Proceedings of the IEEE International Conference on Computer Vision (ICCV), December 2015.

[^7]: A. Krizhevsky, I. Sutskever, and G. E. Hinton, “Imagenet classification with deep convolutional neural networks,” in Advances in neural information processing systems, 2012.

[^8]: K. He, X. Zhang, S. Ren, and J. Sun, “Deep residual learning for image recognition,” in IEEE Conference on Computer Vision and Pattern Recognition (CVPR), 2016.

[^9]: K. Simonyan and A. Zisserman, “Very deep convolutional networks for large-scale image recognition,” in International Conference on Learning Representations, 2015.

[^10]: T. Brown, B. Mann, N. Ryder, et al., “Language models are few-shot learners,” in Advances in Neural Information Processing Systems (H. Larochelle et al., eds.), vol. 33, Curran Associates, Inc., 2020.

[^11]: A. Vaswani, N. Shazeer, N. Parmar, et al., “Attention is all you need,” in Advances in Neural Information Processing Systems (I. Guyon et al., eds.), vol. 30, Curran Associates, Inc., 2017.

[^12]: D. P. Kingma and M. Welling, “Auto-Encoding Variational Bayes,” in 2nd International Conference on Learning Representations, ICLR 2014, Banff, AB, Canada, April 14-16, 2014, Conference Track Proceedings, 2014.

[^13]: I. Goodfellow, J. Pouget-Abadie, et al., “Generative adversarial nets,” in Advances in Neural Information Processing Systems (Z. Ghahramani, M. Welling, et al., eds.), vol. 27, Curran Associates, Inc., 2014.

[^14]: X. Glorot and Y. Bengio, “Understanding the difficulty of training deep feedforward neural networks,” in Proceedings of the Thirteenth International Conference on Artificial Intelligence and Statistics, PMLR, 2010.
