---
layout: post
title: 31 — retype line edit UX
date: 2026-09-22 13:12
modified_date: 2026-12-02 04:25
categories: retype
lang: en
redirect_from: /devlog/31
---

## What
This is actually the issue I was referring to at the end of devlog 28. I noticed it while testing the builds for 1.7.2 and after I saw it I couldn't understand how I didn't notice it before.

There are UX problems with the line edits in the customisation dialog LibraryPathsWidget. The PathDelegate editors.

1. **Width issues:** Instead of truncating the text, the editor grows in width to fit it, so if there is a long path the browse button goes out of view (hard to notice, but it doesn't clip; there is a horizontal scrollbar).
2. **Invisibility:** This issue doesn't appear on the build, but when running from sources, when you activate the editor the text behind the editor is still visible, i.e. the background of the editor is invisible, you can see through it, thus leading to two texts overlapping and hard to see what you're editing. We can't/shouldn't hardcode a background colour, so maybe just hide the thing behind it when it's active?
3. **Manual confirm:** After selecting a path with the browse button, you have to press enter to confirm and exit out of the editor in order for the path to actually be added and to be able to save configuration. It would be better if it confirms automatically after browse.

## Where
PathDelegate creates an editor like this:
```python
    def createEditor(self,
                     parent,  # type: QWidget
                     option,  # type: QStyleOptionViewItem
                     index  # type: QModelIndex
                     ):
        # type: (...) -> QWidget
        data = index.data(Qt.ItemDataRole.EditRole)  # type: object
        if not isinstance(data, str):
            logger.error(f'createEditor: EditRole data at index {index} is not'
                         f' str. Received {data} ({type(data)}).')
            data = ''
        return PathSelector(data, parent)
```

LibraryPathsWidget instantiates it in its initialiser:
```python
    def __init__(self, library_paths, parent=None):
        # type: (LibraryPathsWidget, list[str], QWidget | None) -> None
        QWidget.__init__(self, parent)

        lyt = QFormLayout(self)
        lyt.setContentsMargins(0, 0, 0, 0)
        self.view = QListView()
        self.view.setItemDelegate(PathDelegate())
        self.setModel(library_paths)
        lyt.addRow(self.view)
        # ..
```

Is it PathSelector that needs to be modified, or something here? PathSelector is simply a QWidget with a QLineEdit and a QToolButton, so I wouldn't think it's responsible, but maybe is supposed to set sizehint or policy to allow it to shrink to fit the width of the view.

Ah, PathDelegate inherits Delegate, which has this sizehint:
```python
    def sizeHint(self, option, index):
        # type: (Delegate, QStyleOptionViewItem, QModelIndex) -> QSize
        size = self.toDoc(index).size().toSize()
        size.setHeight(size.height() + self.spacing*2)
        return size
```
I can't remember why, and all the other delegates inherit from it: sdict, rdict, kdict delegates. They seem to have the same issue; when the text is long, the inputs are only partially visible and annoying to use, with a scrollbar at the bottom of the listview that is not likely to be noticed by the user. So ideally we should fix this sizehint.

## Attempts to fix the sizehint
If I remove it altogether, the width problem is the same (and it makes the height inconsistent, too little or too much), so this is not what is causing it. We need to keep it and add also an adjustment for the width.

`size.setWidth(option.rect.width())` or `size.setWidth(option.widget.viewport().width())`[^option-widget] only work after I open and close the editor. The first time there is the width problem even if the text is short or empty. Even when it does help, in the view without the editor, like when the editor is not opened, text too long clips and without scrollbar so it's not ideal (presently at least if you are aware of the scrollbar you can use it to see the entire text).

I don't need word wrap, but to my surprise `self.view.setWordWrap(True)` sorts it and does not add word wrap.

Is it just that it triggers a recalculation? What is the result without the sizehint and with `setWordWrap(True)`? Wrong heights and the widths are correct.

It seems like it affects the height calculation which was wrong already, so with word wrap and with the sizehint that sets the height, that fixes the problem without side effects if all that word wrap affects is the height calculation.

It's actually not just the word wrap but additionally in the sizehint starting from the default height and then setting its height, rather than starting from `self.toDoc(index).size().toSize()`.

New sizehint:
```python
    def sizeHint(self, option, index):
        # type: (Delegate, QStyleOptionViewItem, QModelIndex) -> QSize
        size = super().sizeHint(option, index)
        size.setHeight(
            self.toDoc(index).size().toSize().height() + self.spacing*2)
        return size
```

There is a QListView subclass called ListView used by sdict, rdict, and kdict. Moving it up and modifying LibraryPathsWidget to use it as well, then this issue is solved for all of them in one place.

Except that it doesn't solve it for the others. Ah, I guess I have to change the sizehint on their delegates as well if it also does the doc size thing. No, they all (SDictDelegate, RDictDelegate, KDictDelegate) subclass Delegate, which is the class that has that sizehint, and they don't redefine it. Then is it because they use different editors?

- PathDelegate : PathSelector
- SDictDelegate : SDictEntryEditor
- RDictDelegate : RDictEntryEditor
- KDictDelegate : KDictEntryEditor

None of them define a sizehint.

The other difference is the entry editors are over multiple lines (their layout has 2 rows) whereas PathSelector is only one line (just a line edit with a button next to it).

Tried `self.setHorizontalScrollBarPolicy(Qt.ScrollBarAlwaysOff)` in ListView, but although it hides the scrollbar, it only masks the issue, the width of the line edit is still too large when the data is too long (just the rest of it is out of view).

I suppose in reality only for paths is this commonly a problem, as we don't usually have long entries in sdict, rdict, or kdict, so the wordwrap workaround is be better than nothing.

Commit for now and test build on different platforms.

Idea for diagnosing this further: try to make a MWE (a simple standalone pyqt script that reproduces the issue)

Some time later: I found out it does actually work the same in all of the editors mentioned, it's just that the wordwrap trick only works if the text has characters it can wrap on, like spaces or slashes, and I was testing with one long "word" like awpoefihwaepoufhawepoufhaweiopu. In that case even path selector still gets the width problem. It's not ideal; still better than nothing in that it at least resolves the width problem for most paths, but we should try to find a better solution. We don't actually need it to wrap, so surely there is a way to get that "locked width" side effect more directly.

## Opaque background
In the builds the text doesn't show under the line edit, but it still shows in the area between it and the browse button if the text is long enough. The line edit and button are in a QWidget. Maybe the background of it is transparent by default and there is a setting to make it opaque?

`self.setAutoFillBackground(True)` in PathSelector seems to do it.

## Keybind to open editor
I noticed while testing that without the mouse the only way to open the editor seems to be to tab over to the modify button and press enter on that, no key on an entry opens the editor. While the editor is open keyboard interface is fine on the other hand (esc cancels, enter confirms).

From a search for "qlistview keybind open editor", apparently there is already a keybinding for it, F2, which is the standard keybinding in file explorers to edit a file name on Windows and Linux.

Path selector, rdict, kdict, sdict all have the same function selectedRowIndex which just does stuff on the list view, I should move that to ListView. And then override keyReleaseEvent on ListView and edit selected when enter is pressed. Or some platform-specific key sequence, but I don't see confirm or edit on QKeySequence standard keys, only InsertParagraphSeparator is enter and it's enter on all platforms. It clearly does do other things, but I guess it's not a part of QKeySequence. Never mind, just bind enter [return], it's enter on all platforms, the standard keyboard navigation key that is used to press buttons and open things. Maybe not for editing things (in contexts where enter would open them instead, like file browsers), but for other elements like buttons, to interface with them via the keyboard you tab over and you press enter, so I think enter is what you would expect intuitively.

By the way enter does do something already there, it saves the config. I think that makes it worse because a user trying to modify a path will save the config by accident.

{% include note.html content='
> [!NOTE]
> When I say Enter I mean Return. Enter apparently means the key on the keypad.
' %}

```python
    def selectedRowIndex(self):
        # type: (ListView) -> QModelIndex | None
        selectionModel = self.selectionModel()
        if selectionModel.hasSelection():
            index = selectionModel.selectedRows()[0]
            return index
        return None

    def keyReleaseEvent(self, e):
        # type: (ListView, QKeyEvent) -> None
        if e.key() == Qt.Key.Key_Return:
            index = self.selectedRowIndex()
            if index:
                self.edit(index)
            return
        super().keyReleaseEvent(e)
```

Sadly, even though I return without calling the overridden function when Return is pressed, it still saves the config. It's also now impossible to exit out of the editor with Return because it keeps invoking it, even when it's the editor that is focused rather than the list view.

```retype
    def keyReleaseEvent(self, e):
        # type: (ListView, QKeyEvent) -> None
        if e.key() == Qt.Key.Key_Return:
            index = self.selectedRowIndex()
            if index and self.state() == QListView.State.NoState:
                self.edit(index)
            return
        super().keyReleaseEvent(e)
```

No improvement, because the editor confirmation happens on key press and this gets triggered on key release, so the editor is closed by then.

```retype
    def keyPressEvent(self, e):
        # type: (ListView, QKeyEvent) -> None
        if e.key() == Qt.Key.Key_Return:
            index = self.selectedRowIndex()
            if index and self.state() == QListView.State.NoState:
                self.edit(index)
            return
        super().keyPressEvent(e)
```

That fixes both issues! I guess because save config was on key press rather than key release as well.

## Close editor after browse
Maybe a signal on path selector to emit at the end of browse that can be connected to close the editor to solve the manual confirm issue, because I don't think path selector can close itself.

[https://doc.qt.io/archives/qt-5.15/QAbstractItemView.html]

closeEditor on the ListView. Should also commitData beforehand. These two methods are protected slots that take as an argument the QWidget of the editor concerned. (closeEditor also needs enum EndEditHint as second argument, NoHint / EditNextItem / EditPreviousItem.)

I thought to get the editor from the active row[^editor-from-row] if in editing state, but we can just make the browse signal pass it. Or actually is that not pointless? We obviously need access to the editor to be able to connect to the signal.

It's the delegate that has access to the editor, so that what needs to connect to the signal. Each time an editor is created, store the instance and connect to the signal.

The delegate has no access to the view, so it can't confirm the editor, it can only propagate the signal. LibraryPathsWidget can then connect to that signal when it instantiates the delegate. It needs access to the editor to be able to call confirmEditor, so the delegate's signal should pass it.

New signal both on PathSelector and PathDelegate:
```python
    browsed = pyqtSignal(QWidget)
```

Last line in PathSelector's browse method:
```python
    def browse(self):
        # type: (PathSelector) -> None
        # The set focus lines are a workaround to a qt bug which causes the
        #  application to crash after the QFileDialog is invoked from a
        #  delegate editor
        self.browse_button.setFocus()
        path = QFileDialog.getExistingDirectory(self, self.window_title)
        self.browse_button.setFocus()

        if path:
            self.path_edit.setText(path)
            self.browsed.emit(self)
```

New method on ListView:
```python
    def confirmEditor(self, editor):
        # type: (ListView) -> None
        self.commitData(editor)
        self.closeEditor(editor, PathDelegate.EndEditHint.NoHint)
```

{% include note.html content='
> [!NOTE]
> Normally I would expect QAbstractItemDelegate.EndEditHint.NoHint, but it works also to use the enum on any subclass of it. So also, before, I could have done ListView.State.NoState instead of QListView.State.NoState.
' %}

PathDelegate's createEditor, last three lines:
```python
    def createEditor(self,
                     parent,  # type: QWidget
                     option,  # type: QStyleOptionViewItem
                     index  # type: QModelIndex
                     ):
        # type: (...) -> QWidget
        data = index.data(Qt.ItemDataRole.EditRole)  # type: object
        if not isinstance(data, str):
            logger.error(f'createEditor: EditRole data at index {index} is not'
                         f' str. Received {data} ({type(data)}).')
            data = ''
        editor = PathSelector(data, parent)
        editor.browsed.connect(lambda e: self.browsed.emit(e))
        return editor
```

Kind of confusing because editor and e will be the same widget. I didn't name them the same thing because I'm guessing some type checking tools would complain about shadowing (I'm currently not using any). Which leads me to wonder what would happen if you confused them inside the lambda, since editor is a temporary variable.

[SE 2018, Stefan][https://stackoverflow.com/questions/52699358/python-lambda-capturing-external-variables]
```python
>>> test=123
>>> f = lambda: print(test)
>>> f()
123
>>> del test
>>> f()
Traceback (most recent call last):
  File "<python-input-5>", line 1, in <module>
    f()
    ~^^
  File "<python-input-1>", line 1, in <lambda>
    f = lambda: print(test)
                      ^^^^
NameError: name 'test' is not defined
```

Finally, LibraryPathsWidget is currently doing this in its initialiser:
```python
        self.view.setItemDelegate(PathDelegate())
```

We can change it to this:
```python
        delegate = PathDelegate()
        delegate.browsed.connect(lambda e: self.view.confirmEditor(e))
        self.view.setItemDelegate(delegate)
```

It works, hurrah. and it's indeed a lot nicer to use the interface now.

{% include fin.html %}

[^option-widget]: and why isn't `widget` documented as a member of QStyleOptionViewItem on  [https://doc.qt.io/archives/qt-5.15/qstyleoptionviewitem-members.html]?
[^editor-from-row]: though [there is apparently no way](https://stackoverflow.com/questions/14562600/how-do-i-get-the-current-editor-from-a-qtableview) to get the editor from row or otherwise, short of storing it ourselves when it's created in the delegate.
