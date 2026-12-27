---
layout: post
title: 30 — retype drag and drop
date: 2026-09-22 11:51
modified_date: 2026-12-26 18:31
categories: retype
lang: en
redirect_from: /devlog/30
wip: true
---

## What
[retype#85](https://github.com/plu5/retype/issues/85)

- direct paths
- drag and drop

## Direct paths
What happens at the moment when one adds a direct path to an epub instead of to a folder?

Nothing. No error and it's not in the library.

I think we can change this method in LibraryController:
```python
    def indexLibrary(self, library_paths):
        # type: (LibraryController, list[str]) -> dict[int, LibraryItem]
        book_checksum_list = []
        library_items = {}
        idn = 0
        for library_path in library_paths:
            for root, dirs, files in os.walk(library_path):
                for f in files:
                    if f.lower().endswith(".epub"):
                        path = os.path.join(root, f)
                        checksum = self.checksum(path)
                        if not checksum or checksum in book_checksum_list:
                            continue
                        book_checksum_list.append(checksum)
                        library_items[idn] = LibraryItem(idn, path, checksum)
                        idn += 1
        return library_items
```
to handle also the case of individual files in the library paths:
```python
    def indexLibrary(self, library_paths):
        # type: (LibraryController, list[str]) -> dict[int, LibraryItem]
        book_checksum_list = []
        library_items = {}
        idn = 0

        def handleFile(path):
            nonlocal idn
            if not path.lower().endswith(".epub"):
                return
            checksum = self.checksum(path)
            if not checksum or checksum in book_checksum_list:
                return
            book_checksum_list.append(checksum)
            library_items[idn] = LibraryItem(idn, path, checksum)
            idn += 1

        for library_path in library_paths:
            if os.path.isfile(library_path):
                handleFile(library_path)
                continue
            for root, dirs, files in os.walk(library_path):
                for f in files:
                    handleFile(os.path.join(root, f))

        return library_items
```
Only `idn` is declared nonlocal because the others (`book_checksum_list`, `library_items`) are not reassigned (it's not needed when mutating lists or dictionaries).

{% include fin.html %}
