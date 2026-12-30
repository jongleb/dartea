module Html exposing
    ( Attribute, Html, a, abbr, address, article, aside, audio, b, bdi, bdo
    , blockquote, br, button, canvas, caption, cite, code, col, colgroup
    , datalist, dd, del, details, dfn, div, dl, dt, em, embed, fieldset
    , figcaption, figure, footer, form, h1, h2, h3, h4, h5, h6, header, hr, i
    , iframe, img, input, ins, kbd, label, legend, li, main_, map, mark, math
    , menu, menuitem, meter, nav, node, object, ol, optgroup, option, output
    , p, param, pre, progress, q, rp, rt, ruby, s, samp, section, select
    , small, source, span, strong, sub, summary, sup, table, tbody, td, text
    , textarea, tfoot, th, thead, time, tr, track, u, ul, var, video, wbr
    )

import VirtualDom


type alias Html msg =
    VirtualDom.Node msg


type alias Attribute msg =
    VirtualDom.Attribute msg


node : String -> List (Attribute msg) -> List (Html msg) -> Html msg
node =
    VirtualDom.node


map : (a -> msg) -> Html a -> Html msg
map =
    VirtualDom.map


text : String -> Html msg
text =
    VirtualDom.text


a : List (Attribute msg) -> List (Html msg) -> Html msg
a =
    Elm.Kernel.VirtualDom.node "a"


abbr : List (Attribute msg) -> List (Html msg) -> Html msg
abbr =
    Elm.Kernel.VirtualDom.node "abbr"


address : List (Attribute msg) -> List (Html msg) -> Html msg
address =
    Elm.Kernel.VirtualDom.node "address"


article : List (Attribute msg) -> List (Html msg) -> Html msg
article =
    Elm.Kernel.VirtualDom.node "article"


aside : List (Attribute msg) -> List (Html msg) -> Html msg
aside =
    Elm.Kernel.VirtualDom.node "aside"


audio : List (Attribute msg) -> List (Html msg) -> Html msg
audio =
    Elm.Kernel.VirtualDom.node "audio"


b : List (Attribute msg) -> List (Html msg) -> Html msg
b =
    Elm.Kernel.VirtualDom.node "b"


bdi : List (Attribute msg) -> List (Html msg) -> Html msg
bdi =
    Elm.Kernel.VirtualDom.node "bdi"


bdo : List (Attribute msg) -> List (Html msg) -> Html msg
bdo =
    Elm.Kernel.VirtualDom.node "bdo"


blockquote : List (Attribute msg) -> List (Html msg) -> Html msg
blockquote =
    Elm.Kernel.VirtualDom.node "blockquote"


br : List (Attribute msg) -> List (Html msg) -> Html msg
br =
    Elm.Kernel.VirtualDom.node "br"


button : List (Attribute msg) -> List (Html msg) -> Html msg
button =
    Elm.Kernel.VirtualDom.node "button"


canvas : List (Attribute msg) -> List (Html msg) -> Html msg
canvas =
    Elm.Kernel.VirtualDom.node "canvas"


caption : List (Attribute msg) -> List (Html msg) -> Html msg
caption =
    Elm.Kernel.VirtualDom.node "caption"


cite : List (Attribute msg) -> List (Html msg) -> Html msg
cite =
    Elm.Kernel.VirtualDom.node "cite"


code : List (Attribute msg) -> List (Html msg) -> Html msg
code =
    Elm.Kernel.VirtualDom.node "code"


col : List (Attribute msg) -> List (Html msg) -> Html msg
col =
    Elm.Kernel.VirtualDom.node "col"


colgroup : List (Attribute msg) -> List (Html msg) -> Html msg
colgroup =
    Elm.Kernel.VirtualDom.node "colgroup"


datalist : List (Attribute msg) -> List (Html msg) -> Html msg
datalist =
    Elm.Kernel.VirtualDom.node "datalist"


dd : List (Attribute msg) -> List (Html msg) -> Html msg
dd =
    Elm.Kernel.VirtualDom.node "dd"


del : List (Attribute msg) -> List (Html msg) -> Html msg
del =
    Elm.Kernel.VirtualDom.node "del"


details : List (Attribute msg) -> List (Html msg) -> Html msg
details =
    Elm.Kernel.VirtualDom.node "details"


dfn : List (Attribute msg) -> List (Html msg) -> Html msg
dfn =
    Elm.Kernel.VirtualDom.node "dfn"


div : List (Attribute msg) -> List (Html msg) -> Html msg
div =
    Elm.Kernel.VirtualDom.node "div"


dl : List (Attribute msg) -> List (Html msg) -> Html msg
dl =
    Elm.Kernel.VirtualDom.node "dl"


dt : List (Attribute msg) -> List (Html msg) -> Html msg
dt =
    Elm.Kernel.VirtualDom.node "dt"


em : List (Attribute msg) -> List (Html msg) -> Html msg
em =
    Elm.Kernel.VirtualDom.node "em"


embed : List (Attribute msg) -> List (Html msg) -> Html msg
embed =
    Elm.Kernel.VirtualDom.node "embed"


fieldset : List (Attribute msg) -> List (Html msg) -> Html msg
fieldset =
    Elm.Kernel.VirtualDom.node "fieldset"


figcaption : List (Attribute msg) -> List (Html msg) -> Html msg
figcaption =
    Elm.Kernel.VirtualDom.node "figcaption"


figure : List (Attribute msg) -> List (Html msg) -> Html msg
figure =
    Elm.Kernel.VirtualDom.node "figure"


footer : List (Attribute msg) -> List (Html msg) -> Html msg
footer =
    Elm.Kernel.VirtualDom.node "footer"


form : List (Attribute msg) -> List (Html msg) -> Html msg
form =
    Elm.Kernel.VirtualDom.node "form"


h1 : List (Attribute msg) -> List (Html msg) -> Html msg
h1 =
    Elm.Kernel.VirtualDom.node "h1"


h2 : List (Attribute msg) -> List (Html msg) -> Html msg
h2 =
    Elm.Kernel.VirtualDom.node "h2"


h3 : List (Attribute msg) -> List (Html msg) -> Html msg
h3 =
    Elm.Kernel.VirtualDom.node "h3"


h4 : List (Attribute msg) -> List (Html msg) -> Html msg
h4 =
    Elm.Kernel.VirtualDom.node "h4"


h5 : List (Attribute msg) -> List (Html msg) -> Html msg
h5 =
    Elm.Kernel.VirtualDom.node "h5"


h6 : List (Attribute msg) -> List (Html msg) -> Html msg
h6 =
    Elm.Kernel.VirtualDom.node "h6"


header : List (Attribute msg) -> List (Html msg) -> Html msg
header =
    Elm.Kernel.VirtualDom.node "header"


hr : List (Attribute msg) -> List (Html msg) -> Html msg
hr =
    Elm.Kernel.VirtualDom.node "hr"


i : List (Attribute msg) -> List (Html msg) -> Html msg
i =
    Elm.Kernel.VirtualDom.node "i"


iframe : List (Attribute msg) -> List (Html msg) -> Html msg
iframe =
    Elm.Kernel.VirtualDom.node "iframe"


img : List (Attribute msg) -> List (Html msg) -> Html msg
img =
    Elm.Kernel.VirtualDom.node "img"


input : List (Attribute msg) -> List (Html msg) -> Html msg
input =
    Elm.Kernel.VirtualDom.node "input"


ins : List (Attribute msg) -> List (Html msg) -> Html msg
ins =
    Elm.Kernel.VirtualDom.node "ins"


kbd : List (Attribute msg) -> List (Html msg) -> Html msg
kbd =
    Elm.Kernel.VirtualDom.node "kbd"


label : List (Attribute msg) -> List (Html msg) -> Html msg
label =
    Elm.Kernel.VirtualDom.node "label"


legend : List (Attribute msg) -> List (Html msg) -> Html msg
legend =
    Elm.Kernel.VirtualDom.node "legend"


li : List (Attribute msg) -> List (Html msg) -> Html msg
li =
    Elm.Kernel.VirtualDom.node "li"


main_ : List (Attribute msg) -> List (Html msg) -> Html msg
main_ =
    Elm.Kernel.VirtualDom.node "main"


mark : List (Attribute msg) -> List (Html msg) -> Html msg
mark =
    Elm.Kernel.VirtualDom.node "mark"


math : List (Attribute msg) -> List (Html msg) -> Html msg
math =
    Elm.Kernel.VirtualDom.node "math"


menu : List (Attribute msg) -> List (Html msg) -> Html msg
menu =
    Elm.Kernel.VirtualDom.node "menu"


menuitem : List (Attribute msg) -> List (Html msg) -> Html msg
menuitem =
    Elm.Kernel.VirtualDom.node "menuitem"


meter : List (Attribute msg) -> List (Html msg) -> Html msg
meter =
    Elm.Kernel.VirtualDom.node "meter"


nav : List (Attribute msg) -> List (Html msg) -> Html msg
nav =
    Elm.Kernel.VirtualDom.node "nav"


object : List (Attribute msg) -> List (Html msg) -> Html msg
object =
    Elm.Kernel.VirtualDom.node "object"


ol : List (Attribute msg) -> List (Html msg) -> Html msg
ol =
    Elm.Kernel.VirtualDom.node "ol"


optgroup : List (Attribute msg) -> List (Html msg) -> Html msg
optgroup =
    Elm.Kernel.VirtualDom.node "optgroup"


option : List (Attribute msg) -> List (Html msg) -> Html msg
option =
    Elm.Kernel.VirtualDom.node "option"


output : List (Attribute msg) -> List (Html msg) -> Html msg
output =
    Elm.Kernel.VirtualDom.node "output"


p : List (Attribute msg) -> List (Html msg) -> Html msg
p =
    Elm.Kernel.VirtualDom.node "p"


param : List (Attribute msg) -> List (Html msg) -> Html msg
param =
    Elm.Kernel.VirtualDom.node "param"


pre : List (Attribute msg) -> List (Html msg) -> Html msg
pre =
    Elm.Kernel.VirtualDom.node "pre"


progress : List (Attribute msg) -> List (Html msg) -> Html msg
progress =
    Elm.Kernel.VirtualDom.node "progress"


q : List (Attribute msg) -> List (Html msg) -> Html msg
q =
    Elm.Kernel.VirtualDom.node "q"


rp : List (Attribute msg) -> List (Html msg) -> Html msg
rp =
    Elm.Kernel.VirtualDom.node "rp"


rt : List (Attribute msg) -> List (Html msg) -> Html msg
rt =
    Elm.Kernel.VirtualDom.node "rt"


ruby : List (Attribute msg) -> List (Html msg) -> Html msg
ruby =
    Elm.Kernel.VirtualDom.node "ruby"


s : List (Attribute msg) -> List (Html msg) -> Html msg
s =
    Elm.Kernel.VirtualDom.node "s"


samp : List (Attribute msg) -> List (Html msg) -> Html msg
samp =
    Elm.Kernel.VirtualDom.node "samp"


section : List (Attribute msg) -> List (Html msg) -> Html msg
section =
    Elm.Kernel.VirtualDom.node "section"


select : List (Attribute msg) -> List (Html msg) -> Html msg
select =
    Elm.Kernel.VirtualDom.node "select"


small : List (Attribute msg) -> List (Html msg) -> Html msg
small =
    Elm.Kernel.VirtualDom.node "small"


source : List (Attribute msg) -> List (Html msg) -> Html msg
source =
    Elm.Kernel.VirtualDom.node "source"


span : List (Attribute msg) -> List (Html msg) -> Html msg
span =
    Elm.Kernel.VirtualDom.node "span"


strong : List (Attribute msg) -> List (Html msg) -> Html msg
strong =
    Elm.Kernel.VirtualDom.node "strong"


sub : List (Attribute msg) -> List (Html msg) -> Html msg
sub =
    Elm.Kernel.VirtualDom.node "sub"


summary : List (Attribute msg) -> List (Html msg) -> Html msg
summary =
    Elm.Kernel.VirtualDom.node "summary"


sup : List (Attribute msg) -> List (Html msg) -> Html msg
sup =
    Elm.Kernel.VirtualDom.node "sup"


table : List (Attribute msg) -> List (Html msg) -> Html msg
table =
    Elm.Kernel.VirtualDom.node "table"


tbody : List (Attribute msg) -> List (Html msg) -> Html msg
tbody =
    Elm.Kernel.VirtualDom.node "tbody"


td : List (Attribute msg) -> List (Html msg) -> Html msg
td =
    Elm.Kernel.VirtualDom.node "td"


textarea : List (Attribute msg) -> List (Html msg) -> Html msg
textarea =
    Elm.Kernel.VirtualDom.node "textarea"


tfoot : List (Attribute msg) -> List (Html msg) -> Html msg
tfoot =
    Elm.Kernel.VirtualDom.node "tfoot"


th : List (Attribute msg) -> List (Html msg) -> Html msg
th =
    Elm.Kernel.VirtualDom.node "th"


thead : List (Attribute msg) -> List (Html msg) -> Html msg
thead =
    Elm.Kernel.VirtualDom.node "thead"


time : List (Attribute msg) -> List (Html msg) -> Html msg
time =
    Elm.Kernel.VirtualDom.node "time"


tr : List (Attribute msg) -> List (Html msg) -> Html msg
tr =
    Elm.Kernel.VirtualDom.node "tr"


track : List (Attribute msg) -> List (Html msg) -> Html msg
track =
    Elm.Kernel.VirtualDom.node "track"


u : List (Attribute msg) -> List (Html msg) -> Html msg
u =
    Elm.Kernel.VirtualDom.node "u"


ul : List (Attribute msg) -> List (Html msg) -> Html msg
ul =
    Elm.Kernel.VirtualDom.node "ul"


var : List (Attribute msg) -> List (Html msg) -> Html msg
var =
    Elm.Kernel.VirtualDom.node "var"


video : List (Attribute msg) -> List (Html msg) -> Html msg
video =
    Elm.Kernel.VirtualDom.node "video"


wbr : List (Attribute msg) -> List (Html msg) -> Html msg
wbr =
    Elm.Kernel.VirtualDom.node "wbr"
