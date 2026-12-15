from pygments.token import Comment, Punctuation, Text, Name, String, Generic
from pygments.lexer import RegexLexer


def after_paren(r):
    return r"(?<=\()(%s)" % r


class DuneLexer(RegexLexer):
    name = "dune"

    atom = r'(?:(?!%\{)[^\s();"])+'
    pform = (r'%\{[^\s();"%{}]+\}', String.Backtick)

    tokens = {
        "root": [
            (r";.*$", Comment.Single),
            (r"(\(|\))", Punctuation),
            pform,
            (r"%\{", Name),
            (r":[-\w]+", String.Symbol),
            # placeholders like <arg> and ... that appear in docs
            (r"<[-\w ]+>", Generic.Emph),
            (r"\.\.\.", Generic.Emph),
            (r'"\\>[^\n]*', String.Double),
            (r'"\\\|', String.Double, "string-multiline"),
            (r'"', String, "string"),
            # instead of hardcoding "builtin" names,
            # highlight the first atom in a list differently
            (after_paren(atom), Name.Function),
            (atom, Name),
            (r"\s+", Text),
        ],
        "string": [
            (r'"', String, "#pop"),
            pform,
            (r'\\.|[^"\\%]+|[%\\]', String),
        ],
        "string-multiline": [
            (r"\n", String, "#pop"),
            pform,
            (r'\\.|[^\n\\%]+|[%\\]', String),
        ],
    }
