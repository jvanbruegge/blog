---
title: "A new framework for Syntax with Binders"
date: 2026-06-01
authors:
    - "[Jan van Brügge](https://orcid.org/0000-0003-1560-7326)"
pdf: https://jvanbruegge.github.io/phd-thesis/Thesis.pdf
tags:
    - PhD Thesis
    - Open Access
---
Nominal Isabelle provides powerful tools for meta-theoretic reasoning about syntax of logics or programming languages, in which variables are bound. It has been instrumental to major verification successes, such as Gödel’s incompleteness theorems. However, the existing tooling is not compositional. In particular, it does not support nested recursion, linear binding patterns, or infinitely branching syntax.
It also cannot provide a strengthened induction theorem for inductive definitions like standard β-reduction, as it relies on a syntactic criterion to ensure soundness which rules out many definitions for which such a strengthening would be sound. Taking advantage of recent theoretical advancements that overcome these limitations through a modular approach using the concept of a Map-Restricted Bounded Natural Functor (MRBNF), we develop and implement a new definitional package for binding-aware datatypes and codatatypes in Isabelle/HOL. We also provide semantic criterion for the strengthening of inductive definitions that is able to capture e.g., standard β-reduction in the untyped λ-calculus without the need to add extra side conditions.
Finally, through the new notion of a Multi-Nominal Monad (MN-Monad), we are able to carry the substitutive structure of datatypes through composition and least fixpoint construction, which enables the automatic definition of substitution operators that compose across types.
