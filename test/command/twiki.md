```
% pandoc -f markdown -t twiki
# Heading

Hello *world*.
^D
---+ <a id="heading"></a>Heading

Hello _world_.
```

```
% pandoc -f markdown -t twiki -s --toc --toc-depth=2
# Heading
^D
%TOC{depth="2"}%

---+ <a id="heading"></a>Heading
```
