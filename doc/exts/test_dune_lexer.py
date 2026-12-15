import unittest

from pygments.token import Comment, String

from doc.exts.dune_lexer import DuneLexer


class DuneLexerTests(unittest.TestCase):
    def test_percent_forms(self):
        source = r'''(run dir/%{target}.txt "%{deps}" %{bin:tool})
(run "\%{escaped}" "\\%{after_backslash}")
(run arg;%{comment}
 "\> %{raw}
 "\| %{expanded}
)
'''
        tokens = list(DuneLexer().get_tokens(source))
        self.assertEqual("".join(text for _, text in tokens), source)
        forms = [text for kind, text in tokens if kind is String.Backtick]
        # Embedded and quoted forms are not recognized yet.
        self.assertEqual(forms, ["%{bin:tool}", "%{expanded}"])
        self.assertNotIn((Comment.Single, ";%{comment}"), tokens)
