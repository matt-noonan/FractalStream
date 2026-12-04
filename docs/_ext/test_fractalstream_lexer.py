"""Tests for the FractalStream Pygments lexer: ``pytest docs/_ext``."""

import os
import sys

import pytest
from pygments.token import (
    Comment, Error, Keyword, Name, Number, Operator, Punctuation, String,
    Whitespace,
)

sys.path.insert(0, os.path.dirname(__file__))
from fractalstream_lexer import FractalStreamLexer  # noqa: E402

LEXER = FractalStreamLexer()

EXAMPLE = '''\
@config "Parameters"
C : ℂ as "C =" := -0.12 + 0.75i
T : Table 2 of C
radius : R := 2   # a field named like a keyword

@common
f(z) := z² + C

define shade:
  if z escaped:
    color ⟵ blend (cos (pi m / 20)^2, dark blue, light yellow)

@viewer "Parameter plane" over C
setup:
  center: -0.5
  pixel size: 1/150
  coloring:
    period <- 100
z := 0
iterate z -> f(z) until z escapes
run shade
x := 3.5e-2 + "a\\"b"

@tool "Trace" for "Parameter plane" with shortcut t
on click:
  w := click
  draw circle at w with radius 4 pixels
  for each p in [1, 2, ...
    3]:
    write text("z = ", z) at p
'''


def tokens(src):
    return list(LEXER.get_tokens_unprocessed(src))


def classes(src):
    """Each non-blank token's text and type, in order."""
    return [(v, t) for _, t, v in tokens(src) if t is not Whitespace]


def class_of(src, text, nth=0):
    """The type of the nth token with this text."""
    return [t for v, t in classes(src) if v == text][nth]


def test_round_trip():
    toks = tokens(EXAMPLE)
    assert "".join(v for _, _, v in toks) == EXAMPLE
    pos = 0
    for i, _, v in toks:
        assert i == pos
        pos += len(v)


def test_no_errors():
    assert not [v for v, t in classes(EXAMPLE) if t is Error]


def test_junk_is_an_error():
    assert class_of("x := 1 $ 2", "$") is Error


def test_stanza_headers():
    assert classes('@viewer "J" over C on the sphere') == [
        ("@viewer", Name.Decorator),
        ('"J"', String.Double),
        ("over", Name.Attribute), ("C", Name),
        ("on", Name.Attribute), ("the", Name.Attribute), ("sphere", Name.Attribute),
    ]


@pytest.mark.parametrize("text, ttype", [
    ("if", Keyword), ("escaped", Keyword), ("define", Keyword),
    ("iterate", Keyword), ("until", Keyword), ("run", Keyword),
    ("coloring", Keyword), ("draw", Keyword), ("pixels", Keyword),
    ("pi", Keyword.Constant), ("i", Keyword.Constant),
    ("color", Name.Builtin.Pseudo),
    ("blend", Name.Builtin), ("cos", Name.Builtin), ("dark", Name.Builtin),
    ("text", Name.Builtin),
    ("blue", Name.Constant),
    ("ℂ", Keyword.Type), ("Table", Keyword.Type), ("of", Keyword.Type),
    ("0.12", Number.Float), ("3.5e-2", Number.Float),
    ("100", Number.Integer), ("²", Number.Integer),
    ("⟵", Operator), ("->", Operator), (":=", Operator),
    ("...", Punctuation),
    ("# a field named like a keyword", Comment.Single),
    ("\\\"", String.Escape),
])
def test_classes(text, ttype):
    assert class_of(EXAMPLE, text) is ttype


def test_definitions():
    # @config fields, and settings in a coloring: block, are parameters
    assert class_of(EXAMPLE, "C") is Name.Variable.Global
    assert class_of(EXAMPLE, "period") is Name.Variable.Global
    # functions and code blocks, where defined and where used
    assert class_of(EXAMPLE, "f", 0) is Name.Function
    assert class_of(EXAMPLE, "f", 1) is Name.Function
    assert class_of(EXAMPLE, "shade", 1) is Name.Function
    # variables, including a handler's point
    assert class_of(EXAMPLE, "x") is Name.Variable
    assert class_of(EXAMPLE, "w") is Name.Variable
    # an undefined name
    assert class_of(EXAMPLE, "m") is Name


def test_defined_statement_word_is_not_a_keyword():
    # as in the app: `radius` is a field here, so not a keyword
    assert class_of(EXAMPLE, "radius", 1) is Name.Variable.Global
    assert class_of("draw circle at 0 with radius 1", "radius") is Keyword


def test_handler_event_words():
    assert [t for v, t in classes("on drag-finished:")][:4] == [Keyword] * 4


def test_handler_points():
    assert class_of("on click:\n  w := click\n", "click", 1) is Name.Builtin.Pseudo
    src = "on drag:\n  draw line from drag start to drag end\n"
    assert class_of(src, "drag", 1) is Name.Builtin.Pseudo
    assert class_of(src, "start") is Name.Builtin.Pseudo
    assert class_of(src, "end") is Name.Builtin.Pseudo
    # (elsewhere, `start` is just a name)
    assert class_of("start := 1", "start") is Name.Variable


def test_tool_does_not_see_its_viewers_coordinate():
    src = '@viewer "V" var=w\npass\n\n@tool "T"\non click:\n  draw point at click\n  draw point at w\n'
    assert class_of(src, "w", 1) is Name


def test_overlay_sees_what_a_tool_sees():
    body = '\non refresh:\n  draw point at viewer_center\n'
    viewer = '@viewer "V" over w\npass\n\n'
    tool = class_of(viewer + '@tool "T" for "V"' + body, "viewer_center")
    assert class_of(viewer + '@overlay for "V"' + body, "viewer_center") is tool
    assert class_of(viewer + '@overlay for "V"' + body, "for") is Name.Attribute


def test_overlay_button_shortcut():
    src = '@viewer "V"\npass\n\n@overlay for "V"\nbutton "Fill" with shortcut f\non button "Fill":\n  pass\n'
    assert class_of(src, "shortcut") is Keyword
    assert class_of(src, "f") is Keyword


def test_button_enabled_if():
    src = ('@config "C"\nk : Z := 0\n\n@viewer "V"\npass\n\n@overlay for "V"\n'
           'button "Fill" with shortcut f enabled if k > 0\nbutton "Reset" enabled if k > 1\n'
           'on button "Fill":\n  pass\non button "Reset":\n  pass\n')
    assert class_of(src, "enabled") is Keyword
    assert class_of(src, "enabled", 1) is Keyword


def test_composition_and_standard_library():
    src = "x := (sin ∘ sq)(compose(sq, 2, min(1, 2)))"
    assert class_of(src, "∘") is Operator
    assert class_of(src, "compose") is Name.Builtin
    assert class_of(src, "min") is Name.Builtin


def test_by_name_parameters_and_heap():
    src = "define bump(&a, b):\n  a <- a + b\nn := 0\nrun heap_pop(Q, n, top, w -> re w)\nrun bump(n, 1)"
    assert class_of(src, "&") is Operator
    assert class_of(src, "a") is Name.Variable
    assert class_of(src, "a", 1) is Name.Variable
    assert class_of(src, "heap_pop") is Name.Builtin
    assert class_of("x := lift_path(p, w -> [w], 1)", "lift_path") is Name.Builtin
    # (a one-line function's `&x`, too)
    fn = "g(w, &v) := diff(w, v)"
    assert class_of(fn, "g") is Name.Function
    assert class_of(fn, "v") is Name.Variable
    assert class_of(fn, "v", 1) is Name.Variable


def test_types_only_in_type_position():
    assert class_of("C : C := 0", "C", 1) is Keyword.Type
    assert class_of("z := C", "C") is Name
    assert class_of("p : R x R := (0, 0)", "x") is Keyword.Type
    assert class_of("xs : List of Z := []", "of") is Keyword.Type


def test_hash_in_string_is_not_a_comment():
    assert classes('write "#1" at 0') == [
        ("write", Keyword), ('"#1"', String.Double), ("at", Keyword),
        ("0", Number.Integer),
    ]


def test_combining_marks_in_names():
    # x with a combining hat is one name
    assert classes("x̂ := 1")[0] == ("x̂", Name.Variable)


SPHERE = '''\
@config "Parameters"
c : Ĉ := ∞
p : ℙ¹ := [1 : 0]

@common
function critical_point(w, k):
  critical_point <- w

@viewer "Newton" over z on the sphere
w : Cinf := infinity
[a : b] := p
u, j := chart(w)
d := chordal(w, ∞) + |affine(1, z)|
g := ∂(z^2 + c)/∂c + ⅆw/ⅆz + ⅆ²w/ⅆz²
h := partial(z, z^2) + diff(z, w, 2)
max(x, y) := if x > y then x else y
m := max(1, 2)
q := (w : ℂ̂)
'''


def test_no_errors_in_sphere_example():
    assert not [v for v, t in classes(SPHERE) if t is Error]


@pytest.mark.parametrize("text, ttype", [
    ("Ĉ", Keyword.Type), ("ℂ̂", Keyword.Type), ("Cinf", Keyword.Type),
    ("ℙ", Keyword.Type), ("¹", Keyword.Type),
    ("∞", Keyword.Constant), ("infinity", Keyword.Constant),
    ("∂", Name.Builtin), ("ⅆ", Name.Builtin),
    ("chart", Name.Builtin), ("chordal", Name.Builtin),
    ("affine", Name.Builtin), ("partial", Name.Builtin),
    ("function", Keyword), ("critical_point", Name.Function),
    ("a", Name.Variable), ("b", Name.Variable),
])
def test_sphere_classes(text, ttype):
    assert class_of(SPHERE, text) == ttype


def test_wirtinger_and_wp():
    src = "@viewer \"V\"\nd := diff_bar(|z|^2, z) + ℘'(z, 1, i)\ncolor <- domain_color(d)\n"
    assert class_of(src, "diff_bar") == Name.Builtin
    assert class_of(src, "℘") == Name.Builtin
    assert not [v for v, t in classes(src) if t is Error]


def test_setup_settings():
    src = '@config "P"\nn : Z := 2\n\n@viewer "V" over w\nsetup:\n  center: 0\n  show if: n > 1\ncolor <- if |w| < n then red else blue\n'
    assert class_of(src, "setup") == Keyword
    assert class_of(src, "center") == Keyword
    assert class_of(src, "show") == Keyword
    assert not [v for v, t in classes(src) if t is Error]


def test_d_ends_a_name():
    # (ⅆw is the differential sign, then the name w)
    assert ("w", Name.Variable) in classes("w := 0\ng := ⅆw/ⅆz\n")
    assert ("ⅆw", Name) not in classes("w := 0\ng := ⅆw/ⅆz\n")


def test_own_names_win_over_builtins():
    assert class_of(SPHERE, "max", 1) == Name.Function
