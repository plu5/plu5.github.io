---
layout: post
title: Notes Windows
date: 2026-12-16 06:16
modified_date: 2026-12-16 06:29
categories: os
lang: fr
---

## Commandes
- shutdown /s /t 0
- robocopy /e /dcopy:dat source/a destination/a
  + dat signifie copier Data, Attributes, Timestamps. c'est ainsi pour les fichiers par défaut (/copy:dat) mais pas pour les dossiers si on ne spécifie pas /dcopy:dat.
  + n'oublie pas que contrairement à cp ou mv de linux, robocopy ne copie pas le dossier parent, il copie juste le contenu au chemin qu'on lui donne. c'est pour ça que j'ai indiqué le "/a" dans la commande pour rappeler ce détail, qui indique le nom du sous-dossier à copier qu'il va crée dans la destination.
  + ^ malgré ça, ça copie les métadonnées même au dossier parent qu'il crée, donc en pratique c'est pareil, sauf qu'il ne faut pas oublier de spécifier le sous-dossier dans le chemin de destination.
  + ajouter /l pour faire un dry run

{% include fin.html %}
