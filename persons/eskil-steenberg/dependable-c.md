---
title: dependable c
author: eskil steenberg
website: "https://dependablec.org"
---

# 动机

[2026-12-25] dependable c 这个标题，
让人想起 pieter hintjens 的 scalable c。

在学习 scalable c 这种风格之后，
c 的学习并没有结束，
我发现 region-based memory management 是非常有用的知识，
但是又是 scalable c 中完全没有提到的知识。

# Why not fix C?

反常直觉现象：「消除 UB 反而不安全」

在新的 C 语言标准中，
消除那些本来就不必要的 UB（undefined behavior），
看起来是一个好的事情。

但是如果一个程序员读了新的标准，
原来明确警告他这是 UB 的地方，
现在有明确定义的行为了。

如果他依赖了这个行为，
他的代码在旧的编译器中反而不安全了。

# Warnings

反常直觉现象：「C 编译器不敢加 warning」

Warnings 应该是可以忽略的，
但是 C 编译器有选项可以把 Warnings 当作 Errors，
很多程序员也愿意开启这个选项，
来让自己的代码更严格。

但是如果 C 编译器增加了新的 warning，
这样的代码就没法构建了，
所以这反而导致编译器不敢增加新 warning。

# C++ Compatibility

> We strongly encourage header files to be C++ compatible
> and not contain any functions. We also discourage any use
> of C++ keywords.

# Standard library

TODO

# VLAs are broken

> VLAs where introduced in C99, then made optional in C11
> and then partially made mandatory again in C23. They are
> *not* dependable.

```c
int a[n];  // VLA：n 在运行时才确定
```

> C is a language defined by the fact that memory management
> is done manually. You are in charge of making sure you
> have enough of it and that you don't use more than you
> have. This level of control means that you can control
> when allocations happen.
