module Test.GfmSpec
  ( GfmCase
  , ExtraCheck
  , gfmCases
  , runExtraChecks
  ) where

import Prelude

import Data.Array as Array
import Data.String as String
import CMark
  ( Block(..)
  , Inline(..)
  , commonmarkOptions
  , gfmOptions
  , parse
  , parseWith
  , renderBlocks
  , renderGfmHtml
  , renderHtml
  , renderHtmlWith
  )

type GfmCase =
  { name :: String
  , markdown :: String
  , html :: String
  }

type ExtraCheck =
  { name :: String
  , actual :: String
  , expected :: String
  }

repeatStr :: Int -> String -> String
repeatStr n s = String.joinWith "" (Array.replicate n s)

gfmCases :: Array GfmCase
gfmCases =
  [ -- Tables (GFM 4.10)
    { name: "table-basic"
    , markdown: "| foo | bar |\n| --- | --- |\n| baz | bim |\n"
    , html: "<table>\n<thead>\n<tr>\n<th>foo</th>\n<th>bar</th>\n</tr>\n</thead>\n<tbody>\n<tr>\n<td>baz</td>\n<td>bim</td>\n</tr>\n</tbody>\n</table>\n"
    }
  , { name: "table-alignments"
    , markdown: "| Left | Center | Right | Default |\n| :--- | :----: | ----: | ------- |\n| a | b | c | d |\n"
    , html: "<table>\n<thead>\n<tr>\n<th align=\"left\">Left</th>\n<th align=\"center\">Center</th>\n<th align=\"right\">Right</th>\n<th>Default</th>\n</tr>\n</thead>\n<tbody>\n<tr>\n<td align=\"left\">a</td>\n<td align=\"center\">b</td>\n<td align=\"right\">c</td>\n<td>d</td>\n</tr>\n</tbody>\n</table>\n"
    }
  , { name: "table-no-outer-pipes"
    , markdown: "abc | def\n--- | ---\n1 | 2\n3 | 4\n"
    , html: "<table>\n<thead>\n<tr>\n<th>abc</th>\n<th>def</th>\n</tr>\n</thead>\n<tbody>\n<tr>\n<td>1</td>\n<td>2</td>\n</tr>\n<tr>\n<td>3</td>\n<td>4</td>\n</tr>\n</tbody>\n</table>\n"
    }
  , { name: "table-escaped-pipe"
    , markdown: "| f\\|oo  |\n| ------ |\n| b `\\|` az |\n| b **\\|** im |\n"
    , html: "<table>\n<thead>\n<tr>\n<th>f|oo</th>\n</tr>\n</thead>\n<tbody>\n<tr>\n<td>b <code>|</code> az</td>\n</tr>\n<tr>\n<td>b <strong>|</strong> im</td>\n</tr>\n</tbody>\n</table>\n"
    }
  , { name: "table-escaped-backslash-before-pipe"
    , markdown: "| a \\\\| b |\n| --- | --- |\n| c \\\\| d |\n"
    , html: "<table>\n<thead>\n<tr>\n<th>a \\</th>\n<th>b</th>\n</tr>\n</thead>\n<tbody>\n<tr>\n<td>c \\</td>\n<td>d</td>\n</tr>\n</tbody>\n</table>\n"
    }
  , { name: "table-trailing-escaped-pipe-vs-backslash"
    , markdown: "| a \\|\n| --- |\n| b \\\\|\n"
    , html: "<table>\n<thead>\n<tr>\n<th>a |</th>\n</tr>\n</thead>\n<tbody>\n<tr>\n<td>b \\</td>\n</tr>\n</tbody>\n</table>\n"
    }
  , { name: "table-after-link-ref-def"
    , markdown: "[a]: /url\n| [a] | bar |\n| --- | --- |\n| 1 | 2 |\n"
    , html: "<table>\n<thead>\n<tr>\n<th><a href=\"/url\">a</a></th>\n<th>bar</th>\n</tr>\n</thead>\n<tbody>\n<tr>\n<td>1</td>\n<td>2</td>\n</tr>\n</tbody>\n</table>\n"
    }
  , { name: "table-no-pipe-colon-delim"
    , markdown: "foo\n:---\nbar\n"
    , html: "<table>\n<thead>\n<tr>\n<th align=\"left\">foo</th>\n</tr>\n</thead>\n<tbody>\n<tr>\n<td align=\"left\">bar</td>\n</tr>\n</tbody>\n</table>\n"
    }
  , { name: "table-uneven-rows"
    , markdown: "| abc | def |\n| --- | --- |\n| bar |\n| bar | baz | boo |\n"
    , html: "<table>\n<thead>\n<tr>\n<th>abc</th>\n<th>def</th>\n</tr>\n</thead>\n<tbody>\n<tr>\n<td>bar</td>\n<td></td>\n</tr>\n<tr>\n<td>bar</td>\n<td>baz</td>\n</tr>\n</tbody>\n</table>\n"
    }
  , { name: "table-header-only"
    , markdown: "| abc | def |\n| --- | --- |\n"
    , html: "<table>\n<thead>\n<tr>\n<th>abc</th>\n<th>def</th>\n</tr>\n</thead>\n</table>\n"
    }
  , { name: "table-mismatch-not-table"
    , markdown: "| abc | def |\n| --- |\n| bar |\n"
    , html: "<p>| abc | def |\n| --- |\n| bar |</p>\n"
    }
  , { name: "table-interrupted-by-blockquote"
    , markdown: "| abc | def |\n| --- | --- |\n| bar | baz |\n> bar\n"
    , html: "<table>\n<thead>\n<tr>\n<th>abc</th>\n<th>def</th>\n</tr>\n</thead>\n<tbody>\n<tr>\n<td>bar</td>\n<td>baz</td>\n</tr>\n</tbody>\n</table>\n<blockquote>\n<p>bar</p>\n</blockquote>\n"
    }
  , { name: "table-interrupted-by-atx-heading"
    , markdown: "| a | b |\n| --- | --- |\n| 1 | 2 |\n# Heading\n"
    , html: "<table>\n<thead>\n<tr>\n<th>a</th>\n<th>b</th>\n</tr>\n</thead>\n<tbody>\n<tr>\n<td>1</td>\n<td>2</td>\n</tr>\n</tbody>\n</table>\n<h1>Heading</h1>\n"
    }
  , { name: "table-interrupted-by-fenced-code"
    , markdown: "| a | b |\n| --- | --- |\n| 1 | 2 |\n```\ncode\n```\n"
    , html: "<table>\n<thead>\n<tr>\n<th>a</th>\n<th>b</th>\n</tr>\n</thead>\n<tbody>\n<tr>\n<td>1</td>\n<td>2</td>\n</tr>\n</tbody>\n</table>\n<pre><code>code\n</code></pre>\n"
    }
  , { name: "table-interrupted-by-thematic-break"
    , markdown: "| a | b |\n| --- | --- |\n| 1 | 2 |\n---\n"
    , html: "<table>\n<thead>\n<tr>\n<th>a</th>\n<th>b</th>\n</tr>\n</thead>\n<tbody>\n<tr>\n<td>1</td>\n<td>2</td>\n</tr>\n</tbody>\n</table>\n<hr />\n"
    }
  , { name: "table-interrupted-by-html-block"
    , markdown: "| a | b |\n| --- | --- |\n| 1 | 2 |\n<div>hi</div>\n"
    , html: "<table>\n<thead>\n<tr>\n<th>a</th>\n<th>b</th>\n</tr>\n</thead>\n<tbody>\n<tr>\n<td>1</td>\n<td>2</td>\n</tr>\n</tbody>\n</table>\n<div>hi</div>\n"
    }
  , { name: "table-interrupted-by-list"
    , markdown: "| a | b |\n| --- | --- |\n| 1 | 2 |\n- item\n"
    , html: "<table>\n<thead>\n<tr>\n<th>a</th>\n<th>b</th>\n</tr>\n</thead>\n<tbody>\n<tr>\n<td>1</td>\n<td>2</td>\n</tr>\n</tbody>\n</table>\n<ul>\n<li>item</li>\n</ul>\n"
    }
  , { name: "table-with-inlines-and-unicode"
    , markdown: "| *Item* | Price |\n| :--- | ---: |\n| Café ☕ | **€12** |\n"
    , html: "<table>\n<thead>\n<tr>\n<th align=\"left\"><em>Item</em></th>\n<th align=\"right\">Price</th>\n</tr>\n</thead>\n<tbody>\n<tr>\n<td align=\"left\">Café ☕</td>\n<td align=\"right\"><strong>€12</strong></td>\n</tr>\n</tbody>\n</table>\n"
    }

  -- Strikethrough (GFM 6.5)
  , { name: "strike-double"
    , markdown: "~~Hi~~ Hello, ~there~ world!\n"
    , html: "<p><del>Hi</del> Hello, <del>there</del> world!</p>\n"
    }
  , { name: "strike-mismatched"
    , markdown: "This ~~has a\n\nnew paragraph~~.\n"
    , html: "<p>This ~~has a</p>\n<p>new paragraph~~.</p>\n"
    }
  , { name: "strike-triple-fence"
    , markdown: "~~~nope~~~\n"
    , html: "<pre><code class=\"language-nope~~~\"></code></pre>\n"
    }
  , { name: "strike-inline-triple"
    , markdown: "a ~~~nope~~~ b\n"
    , html: "<p>a ~~~nope~~~ b</p>\n"
    }
  , { name: "strike-mismatch-single-double"
    , markdown: "~foo~~\n\n~~bar~\n"
    , html: "<p>~foo~~</p>\n<p>~~bar~</p>\n"
    }
  , { name: "strike-outer-single-inner-double"
    , markdown: "~foo~~ and ~~bar~\n"
    , html: "<p><del>foo~~ and ~~bar</del></p>\n"
    }
  , { name: "strike-nested-emph"
    , markdown: "~~*deleted emph*~~ and **~~strong del~~**\n"
    , html: "<p><del><em>deleted emph</em></del> and <strong><del>strong del</del></strong></p>\n"
    }
  , { name: "strike-in-image-alt"
    , markdown: "![~~deleted~~ text](/img.png)\n"
    , html: "<p><img src=\"/img.png\" alt=\"deleted text\" /></p>\n"
    }

  -- Task list items (GFM 5.3)
  , { name: "task-list-basic"
    , markdown: "- [ ] foo\n- [x] bar\n- [X] baz\n"
    , html: "<ul>\n<li><input disabled=\"\" type=\"checkbox\"> foo</li>\n<li><input checked=\"\" disabled=\"\" type=\"checkbox\"> bar</li>\n<li><input checked=\"\" disabled=\"\" type=\"checkbox\"> baz</li>\n</ul>\n"
    }
  , { name: "task-list-nested"
    , markdown: "- [x] foo\n  - [ ] bar\n  - [x] baz\n- [ ] bim\n"
    , html: "<ul>\n<li><input checked=\"\" disabled=\"\" type=\"checkbox\"> foo\n<ul>\n<li><input disabled=\"\" type=\"checkbox\"> bar</li>\n<li><input checked=\"\" disabled=\"\" type=\"checkbox\"> baz</li>\n</ul>\n</li>\n<li><input disabled=\"\" type=\"checkbox\"> bim</li>\n</ul>\n"
    }
  , { name: "task-list-loose"
    , markdown: "- [ ] first\n\n- [x] second\n"
    , html: "<ul>\n<li>\n<p><input disabled=\"\" type=\"checkbox\"> first</p>\n</li>\n<li>\n<p><input checked=\"\" disabled=\"\" type=\"checkbox\"> second</p>\n</li>\n</ul>\n"
    }
  , { name: "task-list-non-task"
    , markdown: "- [a] not task\n- [x]nospace\n- [\t] tab\n- \\[x] escaped\n"
    , html: "<ul>\n<li>[a] not task</li>\n<li>[x]nospace</li>\n<li>[\t] tab</li>\n<li>[x] escaped</li>\n</ul>\n"
    }
  , { name: "task-list-newline-after-marker"
    , markdown: "- [x]\n  foo\n"
    , html: "<ul>\n<li><input checked=\"\" disabled=\"\" type=\"checkbox\"> foo</li>\n</ul>\n"
    }
  , { name: "task-list-trailing-space-before-sublist"
    , markdown: "- [ ] \n  - sub\n"
    , html: "<ul>\n<li><input disabled=\"\" type=\"checkbox\"> \n<ul>\n<li>sub</li>\n</ul>\n</li>\n</ul>\n"
    }
  , { name: "task-list-ordered"
    , markdown: "1. [x] done\n2. [ ] todo\n"
    , html: "<ol>\n<li><input checked=\"\" disabled=\"\" type=\"checkbox\"> done</li>\n<li><input disabled=\"\" type=\"checkbox\"> todo</li>\n</ol>\n"
    }

  -- Extended Autolinks (GFM 6.9)
  , { name: "autolink-www"
    , markdown: "Visit www.commonmark.org/help for more information.\n"
    , html: "<p>Visit <a href=\"http://www.commonmark.org/help\">www.commonmark.org/help</a> for more information.</p>\n"
    }
  , { name: "autolink-trailing-punct"
    , markdown: "Visit www.commonmark.org.\n\nVisit www.commonmark.org/a.b.\n"
    , html: "<p>Visit <a href=\"http://www.commonmark.org\">www.commonmark.org</a>.</p>\n<p>Visit <a href=\"http://www.commonmark.org/a.b\">www.commonmark.org/a.b</a>.</p>\n"
    }
  , { name: "autolink-trailing-punct-all-eight"
    , markdown: "https://a.b? https://a.b! https://a.b. https://a.b, https://a.b: https://a.b* https://a.b_ https://a.b~\n"
    , html: "<p><a href=\"https://a.b\">https://a.b</a>? <a href=\"https://a.b\">https://a.b</a>! <a href=\"https://a.b\">https://a.b</a>. <a href=\"https://a.b\">https://a.b</a>, <a href=\"https://a.b\">https://a.b</a>: <a href=\"https://a.b\">https://a.b</a>* <a href=\"https://a.b\">https://a.b</a>_ <a href=\"https://a.b\">https://a.b</a>~</p>\n"
    }
  , { name: "autolink-trailing-quotes-kept"
    , markdown: "https://example.com/a' and https://example.com/a\"\n"
    , html: "<p><a href=\"https://example.com/a'\">https://example.com/a'</a> and <a href=\"https://example.com/a%22\">https://example.com/a&quot;</a></p>\n"
    }
  , { name: "autolink-boundary-chars"
    , markdown: "a (www.a.b) a *www.a.b a _www.a.b a ~www.a.b a [www.a.b\n"
    , html: "<p>a (<a href=\"http://www.a.b\">www.a.b</a>) a *<a href=\"http://www.a.b\">www.a.b</a> a _<a href=\"http://www.a.b\">www.a.b</a> a ~<a href=\"http://www.a.b\">www.a.b</a> a [<a href=\"http://www.a.b\">www.a.b</a></p>\n"
    }
  , { name: "autolink-parens"
    , markdown: "www.google.com/search?q=Markup+(business)\n\n(www.google.com/search?q=Markup+(business))\n"
    , html: "<p><a href=\"http://www.google.com/search?q=Markup+(business)\">www.google.com/search?q=Markup+(business)</a></p>\n<p>(<a href=\"http://www.google.com/search?q=Markup+(business)\">www.google.com/search?q=Markup+(business)</a>)</p>\n"
    }
  , { name: "autolink-entity-strip"
    , markdown: "www.google.com/search?q=commonmark&hl=en\n\nwww.google.com/search?q=commonmark&hl;\n"
    , html: "<p><a href=\"http://www.google.com/search?q=commonmark&amp;hl=en\">www.google.com/search?q=commonmark&amp;hl=en</a></p>\n<p><a href=\"http://www.google.com/search?q=commonmark\">www.google.com/search?q=commonmark</a>&amp;hl;</p>\n"
    }
  , { name: "autolink-real-html5-entities"
    , markdown: "www.example.com&copy; www.example.com&amp; www.example.com&gt; www.example.com&lt;\n"
    , html: "<p><a href=\"http://www.example.com\">www.example.com</a>© <a href=\"http://www.example.com\">www.example.com</a>&amp; <a href=\"http://www.example.com\">www.example.com</a>&gt; <a href=\"http://www.example.com\">www.example.com</a>&lt;</p>\n"
    }
  , { name: "autolink-backslash-escapes"
    , markdown: "https\\://example.com www\\.example.com foo\\@bar.com\n"
    , html: "<p>https://example.com www.example.com foo@bar.com</p>\n"
    }
  , { name: "autolink-post-inline-boundaries"
    , markdown: "`code`www.example.com <span>a</span>www.example.com [foo](/bar)www.example.com `code`foo@bar.com <span>a</span>foo@bar.com [foo](/bar)foo@bar.com\n"
    , html: "<p><code>code</code>www.example.com <span>a</span>www.example.com <a href=\"/bar\">foo</a>www.example.com <code>code</code>foo@bar.com <span>a</span>foo@bar.com <a href=\"/bar\">foo</a>foo@bar.com</p>\n"
    }
  , { name: "autolink-underscore-domain-reject"
    , markdown: "www.a_b.c_d\n\nwww.a_b.c.d\n"
    , html: "<p>www.a_b.c_d</p>\n<p><a href=\"http://www.a_b.c.d\">www.a_b.c.d</a></p>\n"
    }
  , { name: "autolink-http-https"
    , markdown: "http://example.com and https://example.com/ok?x=1&y=2!\n"
    , html: "<p><a href=\"http://example.com\">http://example.com</a> and <a href=\"https://example.com/ok?x=1&amp;y=2\">https://example.com/ok?x=1&amp;y=2</a>!</p>\n"
    }
  , { name: "autolink-email"
    , markdown: "foo@bar.baz\n"
    , html: "<p><a href=\"mailto:foo@bar.baz\">foo@bar.baz</a></p>\n"
    }
  , { name: "autolink-email-trailing-punct-and-reject"
    , markdown: "foo@bar.com. foo@bar.com- foo@bar.com_ hello+xyz@mail.example hello@mail+xyz.example\n"
    , html: "<p><a href=\"mailto:foo@bar.com\">foo@bar.com</a>. foo@bar.com- foo@bar.com_ <a href=\"mailto:hello+xyz@mail.example\">hello+xyz@mail.example</a> hello@mail+xyz.example</p>\n"
    }
  , { name: "autolink-mailto-xmpp-and-ftp"
    , markdown: "mailto:foo@bar.com mailto:foo@bar.com. xmpp:foo@bar.baz/txt ftp://user@example.com\n"
    , html: "<p><a href=\"mailto:foo@bar.com\">mailto:foo@bar.com</a> <a href=\"mailto:foo@bar.com\">mailto:foo@bar.com</a>. <a href=\"xmpp:foo@bar.baz/txt\">xmpp:foo@bar.baz/txt</a> ftp://user@example.com</p>\n"
    }
  , { name: "autolink-not-in-code-or-link"
    , markdown: "`https://example.com` and [https://example.com](https://other.org)\n"
    , html: "<p><code>https://example.com</code> and <a href=\"https://other.org\">https://example.com</a></p>\n"
    }

  -- CommonMark 0.31.2 edge-case and mutation-killing regressions
  , { name: "cm-html4-blank-in-blockquote"
    , markdown: "> <!DOCTYPE html\n>\n> *bar*\n"
    , html: "<blockquote>\n<!DOCTYPE html\n\n*bar*\n</blockquote>\n"
    }
  , { name: "cm-empty-list-after-refdef"
    , markdown: "[foo]: /url\n-\n"
    , html: "<ul>\n<li></li>\n</ul>\n"
    }
  , { name: "cm-empty-list-after-refdef-in-blockquote"
    , markdown: "> [foo]: /url\n> -\n"
    , html: "<blockquote>\n<ul>\n<li></li>\n</ul>\n</blockquote>\n"
    }
  , { name: "cm-bare-cr-and-crlf-line-endings"
    , markdown: "foo\rbar\r\nbaz\r\rqux"
    , html: "<p>foo\nbar\nbaz</p>\n<p>qux</p>\n"
    }
  , { name: "cm-surrogate-and-boundary-numeric-refs"
    , markdown: "&#xD800; &#xDFFF; &#55296; &#57343; &#0; &#x0; &#x10FFFF; &#x110000;\n"
    , html: "<p>\xFFFD \xFFFD \xFFFD \xFFFD \xFFFD \xFFFD \x10FFFF \xFFFD</p>\n"
    }
  , { name: "cm-astral-uri-percent-encoding"
    , markdown: "[emoji](/path/😀) [pct](/a%20b%2Gc%2%)\n"
    , html: "<p><a href=\"/path/%F0%9F%98%80\">emoji</a> <a href=\"/a%20b%252Gc%252%25\">pct</a></p>\n"
    }
  , { name: "cm-two-cp-entities-in-unescape"
    , markdown: "[x](/&NotEqualTilde; \"&NotEqualTilde;\")\n\n```&acE;\n```\n"
    , html: "<p><a href=\"/%E2%89%82%CC%B8\" title=\"\x2242" <> "\x0338" <> "\">x</a></p>\n<pre><code class=\"language-\x223E" <> "\x0333" <> "\"></code></pre>\n"
    }
  , { name: "cm-three-cp-unicode-casefold"
    , markdown: "[\xFB03]\n\n[ffi]: /ligature\n"
    , html: "<p><a href=\"/ligature\">\xFB03</a></p>\n"
    }
  , { name: "cm-u3000-ideographic-whitespace"
    , markdown: "*\x3000" <> "a\x3000" <> "*\n"
    , html: "<p>*\x3000" <> "a\x3000" <> "*</p>\n"
    }
  , { name: "cm-search-html-block-type6"
    , markdown: "foo\n<search>\n*bar*\n</search>\n"
    , html: "<p>foo</p>\n<search>\n*bar*\n</search>\n"
    }
  , { name: "cm-textarea-html-block-type1-close"
    , markdown: "<textarea>\nfoo\n</textarea>\nbar\n"
    , html: "<textarea>\nfoo\n</textarea>\n<p>bar</p>\n"
    }
  , { name: "cm-32-paren-link-dest-limit"
    , markdown: "[ok](" <> repeatStr 32 "(" <> "x" <> repeatStr 32 ")" <> ") [no](" <> repeatStr 33 "(" <> "x" <> repeatStr 33 ")" <> ")\n"
    , html: "<p><a href=\"" <> repeatStr 32 "(" <> "x" <> repeatStr 32 ")" <> "\">ok</a> [no](" <> repeatStr 33 "(" <> "x" <> repeatStr 33 ")" <> ")</p>\n"
    }
  , { name: "cm-999-char-link-label-limit"
    , markdown: let l999 = repeatStr 999 "a"
                    l1000 = repeatStr 1000 "b"
                in "[" <> l999 <> "]: /ok\n[" <> l1000 <> "]: /no\n\n[" <> l999 <> "] [" <> l1000 <> "]\n"
    , html: let l999 = repeatStr 999 "a"
                l1000 = repeatStr 1000 "b"
            in "<p>[" <> l1000 <> "]: /no</p>\n<p><a href=\"/ok\">" <> l999 <> "</a> [" <> l1000 <> "]</p>\n"
    }
  , { name: "cm-63-char-email-label-limit"
    , markdown: let d63 = repeatStr 63 "b"
                    d64 = repeatStr 64 "b"
                in "<a@" <> d63 <> ".com> <a@" <> d64 <> ".com>\n"
    , html: let d63 = repeatStr 63 "b"
                d64 = repeatStr 64 "b"
            in "<p><a href=\"mailto:a@" <> d63 <> ".com\">a@" <> d63 <> ".com</a> &lt;a@" <> d64 <> ".com&gt;</p>\n"
    }

  -- Combined GFM + Unicode supplementary plane + null-byte + pathological stress tests
  , { name: "combined-gfm-unicode-astral"
    , markdown: "# Title 😀\n\n| Feature | Status |\n| --- | :---: |\n| ~~Old~~ **New** | https://example.com |\n\n- [x] Ship 🚀\n"
    , html: "<h1>Title 😀</h1>\n<table>\n<thead>\n<tr>\n<th>Feature</th>\n<th align=\"center\">Status</th>\n</tr>\n</thead>\n<tbody>\n<tr>\n<td><del>Old</del> <strong>New</strong></td>\n<td align=\"center\"><a href=\"https://example.com\">https://example.com</a></td>\n</tr>\n</tbody>\n</table>\n<ul>\n<li><input checked=\"\" disabled=\"\" type=\"checkbox\"> Ship 🚀</li>\n</ul>\n"
    }
  , { name: "unicode-null-replacement"
    , markdown: "a\x00" <> "b\n"
    , html: "<p>a\xFFFD" <> "b</p>\n"
    }
  , { name: "unicode-casefold-eszett-gfm"
    , markdown: "[ẞ] ~~**€100**~~\n\n[ss]: /euro \"£50\"\n"
    , html: "<p><a href=\"/euro\" title=\"£50\">ẞ</a> <del><strong>€100</strong></del></p>\n"
    }
  , { name: "pathological-unmatched-delims"
    , markdown: "*a *a *a *a *a *a *a *a *a *a *a *a *a *a *a *a\n"
    , html: "<p>*a *a *a *a *a *a *a *a *a *a *a *a *a *a *a *a</p>\n"
    }
  , { name: "pathological-unmatched-brackets"
    , markdown: "[[[[[[[[[[[[[[[[[[[[foo\n"
    , html: "<p>[[[[[[[[[[[[[[[[[[[[foo</p>\n"
    }
  , { name: "pathological-unmatched-backticks"
    , markdown: "` `` ``` ```` ````` `````` ```````\n"
    , html: "<p>` `` ``` ```` ````` `````` ```````</p>\n"
    }
  ]

-- Selective API flag checks, AST structure checks (including Image child autolinking),
-- and non-trivial pathological stress tests verifying O(N) runtime and stack safety.
runExtraChecks :: Unit -> Array ExtraCheck
runExtraChecks _ =
  let
    combinedSample = "| a | b |\n| --- | --- |\n| ~~x~~ | www.example.com |\n\n- [x] task\n"
    onlyTables = renderHtmlWith (commonmarkOptions { gfmTables = true }) combinedSample
    onlyStrike = renderHtmlWith (commonmarkOptions { gfmStrikethrough = true }) "~~x~~ www.example.com\n\n- [x] task\n"
    onlyAutolinks = renderHtmlWith (commonmarkOptions { gfmAutolinks = true }) "~~x~~ www.example.com\n\n- [x] task\n"
    onlyTaskLists = renderHtmlWith (commonmarkOptions { gfmTaskLists = true }) "~~x~~ www.example.com\n\n- [x] task\n"

    imgGfmAst = case parseWith gfmOptions "![www.example.com](/img.png)\n" of
      Document [ Paragraph [ Image img ] ] ->
        case img.children of
          [ Link l ] | l.dest == "http://www.example.com" -> "image-child-autolink-ok"
          _ -> "image-child-not-autolinked"
      _ -> "unexpected-ast"

    imgCmAst = case parseWith commonmarkOptions "![www.example.com](/img.png)\n" of
      Document [ Paragraph [ Image img ] ] ->
        case img.children of
          [ Text "www.example.com" ] -> "image-child-plain-ok"
          _ -> "unexpected-cm-children"
      _ -> "unexpected-ast"

    -- Stress 1: 15K-char GFM table row (verifies iterative splitTableRow)
    a15k = repeatStr 15000 "a"
    c15k = repeatStr 15000 "c"
    row15kOut = renderGfmHtml ("| " <> a15k <> " | b |\n| --- | --- |\n| " <> c15k <> " | d |\n")
    row15kExp = "<table>\n<thead>\n<tr>\n<th>" <> a15k <> "</th>\n<th>b</th>\n</tr>\n</thead>\n<tbody>\n<tr>\n<td>" <> c15k <> "</td>\n<td>d</td>\n</tr>\n</tbody>\n</table>\n"

    -- Stress 2: 12000-column GFM table (verifies iterative sequenceMaybe and splitTableRow)
    cols12k = 12000
    tbl12kMd =
      "| " <> String.joinWith " | " (Array.replicate cols12k "h") <> " |\n"
        <> "| " <> String.joinWith " | " (Array.replicate cols12k "---") <> " |\n"
        <> "| " <> String.joinWith " | " (Array.replicate cols12k "v") <> " |\n"
    tbl12kOut = renderGfmHtml tbl12kMd
    tbl12kExp =
      "<table>\n<thead>\n<tr>\n"
        <> repeatStr cols12k "<th>h</th>\n"
        <> "</tr>\n</thead>\n<tbody>\n<tr>\n"
        <> repeatStr cols12k "<td>v</td>\n"
        <> "</tr>\n</tbody>\n</table>\n"

    -- Stress 3: 2500-delim emphasis openersBottom invalidation
    emph2500Md = repeatStr 2500 "_a " <> repeatStr 2500 "_a*b_ " <> "\n"
    emph2500Out = renderHtml emph2500Md
    emph2500Exp = "<p>" <> repeatStr 2500 "_a " <> repeatStr 2499 "<em>a*b</em> " <> "<em>a*b</em></p>\n"

    -- Stress 4: 5000 trailing GFM parens
    parens5k = repeatStr 5000 ")"
    parens5kOut = renderGfmHtml ("https://example.com/" <> parens5k <> "\n")
    parens5kExp = "<p><a href=\"https://example.com/\">https://example.com/</a>" <> parens5k <> "</p>\n"

    -- Stress 5: 3000 unclosed inline HTML comments (with and without trailing '>')
    cmt3kOut = renderHtml ("x " <> repeatStr 3000 "<!-- " <> "\n")
    cmt3kExp = "<p>x " <> repeatStr 2999 "&lt;!-- " <> "&lt;!--</p>\n"
    cmt3kGtOut = renderHtml ("x " <> repeatStr 3000 "<!-- " <> ">\n")
    cmt3kGtExp = "<p>x " <> repeatStr 3000 "&lt;!-- " <> "&gt;</p>\n"

    -- Stress 6: 3000 unclosed open tags (with and without '>'), processing instructions, CDATA
    tag3kOut = renderHtml ("x " <> repeatStr 3000 "<a b=' " <> "\n")
    tag3kExp = "<p>x " <> repeatStr 2999 "&lt;a b=' " <> "&lt;a b='</p>\n"
    tag3kGtOut = renderHtml ("x <a b=\"" <> repeatStr 3000 "<a b=' " <> "! >\n")
    tag3kGtExp = "<p>x &lt;a b=&quot;" <> repeatStr 3000 "&lt;a b=' " <> "! &gt;</p>\n"
    pi3kOut = renderHtml ("x " <> repeatStr 3000 "<? " <> ">\n")
    pi3kExp = "<p>x " <> repeatStr 3000 "&lt;? " <> "&gt;</p>\n"
    cd3kOut = renderHtml ("x " <> repeatStr 3000 "<![CDATA[ " <> ">\n")
    cd3kExp = "<p>x " <> repeatStr 3000 "&lt;![CDATA[ " <> "&gt;</p>\n"

    -- Stress 7: 1500 unmatched brackets + links + 150 distinct unmatched backticks
    brkOut = renderHtml (repeatStr 1500 "[" <> repeatStr 1000 "[a](/b)" <> "\n")
    brkExp = "<p>" <> repeatStr 1500 "[" <> repeatStr 1000 "<a href=\"/b\">a</a>" <> "</p>\n"
    btRuns = String.joinWith " " (map (\k -> repeatStr k "`") (Array.range 1 150))
    btOut = renderHtml (btRuns <> "\n")
    btExp = "<p>" <> btRuns <> "</p>\n"
  in
    [ { name: "api-only-tables"
      , actual: onlyTables
      , expected: "<table>\n<thead>\n<tr>\n<th>a</th>\n<th>b</th>\n</tr>\n</thead>\n<tbody>\n<tr>\n<td>~~x~~</td>\n<td>www.example.com</td>\n</tr>\n</tbody>\n</table>\n<ul>\n<li>[x] task</li>\n</ul>\n"
      }
    , { name: "api-only-strikethrough"
      , actual: onlyStrike
      , expected: "<p><del>x</del> www.example.com</p>\n<ul>\n<li>[x] task</li>\n</ul>\n"
      }
    , { name: "api-only-autolinks"
      , actual: onlyAutolinks
      , expected: "<p>~~x~~ <a href=\"http://www.example.com\">www.example.com</a></p>\n<ul>\n<li>[x] task</li>\n</ul>\n"
      }
    , { name: "api-only-tasklists"
      , actual: onlyTaskLists
      , expected: "<p>~~x~~ www.example.com</p>\n<ul>\n<li><input checked=\"\" disabled=\"\" type=\"checkbox\"> task</li>\n</ul>\n"
      }
    , { name: "api-parse-renderBlocks"
      , actual: renderBlocks (parse "*hi*\n")
      , expected: "<p><em>hi</em></p>\n"
      }
    , { name: "ast-image-child-autolink-gfm"
      , actual: imgGfmAst
      , expected: "image-child-autolink-ok"
      }
    , { name: "ast-image-child-plain-cm"
      , actual: imgCmAst
      , expected: "image-child-plain-ok"
      }
    , { name: "stress-15k-table-row"
      , actual: row15kOut
      , expected: row15kExp
      }
    , { name: "stress-12k-table-cols"
      , actual: tbl12kOut
      , expected: tbl12kExp
      }
    , { name: "stress-emph-openersbottom-2500"
      , actual: emph2500Out
      , expected: emph2500Exp
      }
    , { name: "stress-gfm-5000-parens"
      , actual: parens5kOut
      , expected: parens5kExp
      }
    , { name: "stress-3000-unclosed-comment"
      , actual: cmt3kOut
      , expected: cmt3kExp
      }
    , { name: "stress-3000-unclosed-comment-gt"
      , actual: cmt3kGtOut
      , expected: cmt3kGtExp
      }
    , { name: "stress-3000-unclosed-open-tag"
      , actual: tag3kOut
      , expected: tag3kExp
      }
    , { name: "stress-3000-unclosed-open-tag-gt"
      , actual: tag3kGtOut
      , expected: tag3kGtExp
      }
    , { name: "stress-3000-unclosed-pi"
      , actual: pi3kOut
      , expected: pi3kExp
      }
    , { name: "stress-3000-unclosed-cdata"
      , actual: cd3kOut
      , expected: cd3kExp
      }
    , { name: "stress-1500-brackets-1000-links"
      , actual: brkOut
      , expected: brkExp
      }
    , { name: "stress-150-distinct-backticks"
      , actual: btOut
      , expected: btExp
      }
    ]
