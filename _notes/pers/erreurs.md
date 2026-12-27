---
layout: post
title: Erreurs que je fais souvent
date: 2026-05-25 20:25
modified_date: 2026-12-21 05:01
categories:
lang: fr
---

## La liste
- confonds return, break, et continue
  + et je perds trop de temps à déboguer ensuite
- logique multiclause (if, and, or)
- bits dans chaque caractère hex (4 bits)
  + octet = 2 caractères hex
  + 12 derniers octets = 24 derniers caractères
  + 4 octets big endian 12 34 56 78
  + 4 octets lil endian 78 56 34 12

{% include fin.html %}
