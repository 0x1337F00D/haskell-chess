import re

with open("src/Chess/Core/Rules/Common.hs", "r") as f:
    code = f.read()

old_frag = """        tag = MGI.getTag gm
        pt = MGI.getP1 gm
        f = fromTSquare (MGI.getFrom gm)
        t = fromTSquare (MGI.getTo gm)

        isPawn = tag == MGI.tagEnPassant || tag == MGI.tagPromotion || tag == MGI.tagPromotionCapture || pt == T.Pawn

        newEP = if tag == MGI.tagQuiet && isPawn && isDoublePush f t
                then toSquare (Square (getFile f) (epRank (colorVal @(Opposite c))))
                else T.NoSquare"""

new_frag = """        tag = MGI.getTag gm
        pt = MGI.getP1 gm
        f = MGI.getFrom gm
        t = MGI.getTo gm

        isPawn = tag == MGI.tagEnPassant || tag == MGI.tagPromotion || tag == MGI.tagPromotionCapture || pt == T.Pawn

        newEP = if tag == MGI.tagQuiet && isPawn && isDoublePush (fromTSquare f) (fromTSquare t)
                then toSquare (Square (getFile (fromTSquare f)) (epRank (colorVal @(Opposite c))))
                else T.NoSquare"""

code = code.replace(old_frag, new_frag)

with open("src/Chess/Core/Rules/Common.hs", "w") as f:
    f.write(code)

print("Patched!")
