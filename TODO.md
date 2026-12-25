探索在 meta-lisp 中实现 the little learner

- 重点在于用「写解释器」的方式，
  处理动态类型语言中扩展函数的问题。

meta-lisp 放弃自举，用 C 重新实现编译器

pheno-lisp -- 在 meta-lisp 的自举编译器中实现

- 很简单，就是去掉类型检查，
  外加删除类型相关的语法位置，
  或者直接兼容有类型声明的，
  和没有类型声明的语法。

post-lisp -- 或 chimera-lisp

- 逻辑式语言 + tuple 数据库
- hypergraph rewrite + 函数式语言
  - hypergraph rewrite 依赖 函数式语言
  - hypergraph rewrite 是为了支持用户自定义求解器
  - 函数式语言可以用 pheno-lisp
    或者说 hypergraph 和 逻辑式语言
    可以是 pheno-lisp 的扩展？
    - 这样就回归古典的 scheme 了。
      可以带有 macro system，
      或者说不应该有 pheno-lisp，
      而应该直接做 chimera-lisp。
  - post-lisp 本身可以有类型系统，
    这与 cell complex algebra 近似。
    这是编译层实现的时。
    底层还是可以用 pheno-lisp？

# 项目

项目 / 风铃 -- 项目简介 + 题解 + 连接到 智能体与符号学
项目 / 元语
- x-lisp 方面，文档要足够指导用户安装和使用 meta-lisp

# 深度学习

~/study/persons/simon-j-d-prince/

# 文学式编程

[文学式编程] 关于读代码与写代码的研究
[文学式编程] 读 knuth 文学式编程的书
[文学式编程] 读 niklaus wirth 关于编程的书
