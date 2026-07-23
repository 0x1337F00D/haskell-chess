import re

with open("src/Chess/Core/Rules/Common.hs", "r") as f:
    code = f.read()

old_update = """updateCastlingRights :: forall c. KnownColor c => GS.GameState -> Move c -> GS.GameState
updateCastlingRights gs m =
  let c = colorVal @c
      (from, to) = case m of
                     QuietMove f t _ -> (f, t)
                     CaptureMove f t _ _ -> (f, t)
                     PromotionMove f t _ -> (f, t)
                     PromotionCaptureMove f t _ _ -> (f, t)
                     CastlingMove f t -> (f, t)
                     EnPassantMove f t -> (f, t)
                     DropMove _ t -> (t, t)
                     Castling960Move k r -> (k, r)

      -- 1. Remove rights if 'from' or 'to' was a rook (or captured rook)
      gs1 = GS.removeCastlingRight gs (toSquare from)
      gs2 = GS.removeCastlingRight gs1 (toSquare to)

      -- 2. Remove color rights if King moved
      isKing = case m of
                 QuietMove _ _ pt -> pt == King
                 CaptureMove _ _ pt _ -> pt == King
                 CastlingMove _ _ -> True
                 Castling960Move _ _ -> True
                 _ -> False

      mask = if c == White then complement BB.bbRank1 else complement BB.bbRank8
  in if isKing
     then gs2 { GS.castlingRights = GS.castlingRights gs2 .&. mask }
     else gs2"""

new_update = """updateCastlingRights :: forall c. KnownColor c => GS.GameState -> Move c -> GS.GameState
updateCastlingRights gs (Move gm) =
  let c = colorVal @c
      tag = MGI.getTag gm
      f = fromTSquare (MGI.getFrom gm)
      t = fromTSquare (MGI.getTo gm)
      pt = MGI.getP1 gm

      (from, to) = if tag == MGI.tagDrop then (t, t) else (f, t)

      -- 1. Remove rights if 'from' or 'to' was a rook (or captured rook)
      gs1 = GS.removeCastlingRight gs (toSquare from)
      gs2 = GS.removeCastlingRight gs1 (toSquare to)

      -- 2. Remove color rights if King moved
      isKing = tag == MGI.tagCastling || tag == MGI.tagCastling960 || pt == T.King

      mask = if c == White then complement BB.bbRank1 else complement BB.bbRank8
  in if isKing
     then gs2 { GS.castlingRights = GS.castlingRights gs2 .&. mask }
     else gs2"""

if old_update in code:
    code = code.replace(old_update, new_update)
    with open("src/Chess/Core/Rules/Common.hs", "w") as f:
        f.write(code)
    print("Patched!")
else:
    print("Could not find old updateCastlingRights")
