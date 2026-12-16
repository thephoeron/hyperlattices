# HYPERLATTICES

Finite lattices, hyperlattices, superlattices and Morgado hyperlattices for
Common Lisp, following the axioms of the published literature. Portable ANSI
Common Lisp with no dependencies.

- [README](https://github.com/thephoeron/hyperlattices#readme): the
  definitions the library follows, with references, a quick start, and the
  choices the definitions leave open.
- [API reference](api.md): every exported symbol, generated from the
  docstrings by `t/tools/api-reference.lisp`.
- [Changelog](https://github.com/thephoeron/hyperlattices/blob/main/CHANGELOG.md)

```lisp
(ql:quickload "hyperlattices")

(let ((m3 (hyperlattices:diamond-lattice)))
  (list (hyperlattices:distributive-p m3)
        (hyperlattices:width m3)))
;; => (NIL 3)
```

---

The Hyperlattice project logo generated with [Midjourney](https://www.midjourney.com) 5.1

Copyright &copy; 2023--2026, ["the Phoeron" Colin J.E. Lupton](https://thephoeron.github.io/). Released under the MIT License.

Back to [//thephoeron.github.io](https://thephoeron.github.io)
