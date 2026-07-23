import re

with open("src/Chess/Core/Rules/Common.hs", "r") as f:
    code = f.read()

# Add import
import_str = "import qualified Chess.Board.Validation as Val\n"
new_import_str = import_str + "import qualified Chess.Board.MoveGen.Internal as MGI\n"
code = code.replace(import_str, new_import_str)

# Replace applyMoveBase
old_apply = """applyMoveBase :: forall c. KnownColor c => Move c -> Base.Board -> Base.Board
applyMoveBase m b =
    let c = toColor (colorVal @c)
        oppC = Base.oppositeColor c
    in case m of
       QuietMove f t pt ->
          Base.unsafeMovePiece b (toSquare f) (toSquare t) c (toPieceType pt)

       CaptureMove f t pt cap ->
          let b1 = Base.unsafeRemovePiece b (toSquare t) oppC (toPieceType cap)
          in Base.unsafeMovePiece b1 (toSquare f) (toSquare t) c (toPieceType pt)

       PromotionMove f t promo ->
          let b1 = Base.unsafeRemovePiece b (toSquare f) c T.Pawn
              promoPiece = T.Piece c (toPieceType promo)
          in Base.unsafePutPiece b1 (toSquare t) promoPiece

       PromotionCaptureMove f t promo cap ->
          let b1 = Base.unsafeRemovePiece b (toSquare f) c T.Pawn
              b2 = Base.unsafeRemovePiece b1 (toSquare t) oppC (toPieceType cap)
              promoPiece = T.Piece c (toPieceType promo)
          in Base.unsafePutPiece b2 (toSquare t) promoPiece

       CastlingMove f t ->
          let b1 = Base.unsafeMovePiece b (toSquare f) (toSquare t) c T.King
              (rf, rt) = getCastlingRookMove f t
          in Base.unsafeMovePiece b1 (toSquare rf) (toSquare rt) c T.Rook

       EnPassantMove f t ->
          let capSq = getEpCapturedSquare f t
              b1 = Base.unsafeRemovePiece b (toSquare capSq) oppC T.Pawn
          in Base.unsafeMovePiece b1 (toSquare f) (toSquare t) c T.Pawn

       DropMove p t ->
          let dropPiece = T.Piece c (toPieceType p)
          in Base.putPiece b (toSquare t) dropPiece

       Castling960Move k r ->
          let
              (Square kf kr) = k
              (Square rf _) = r
              isKingSide = fromEnum rf > fromEnum kf
              rank = kr

              -- Target Files
              -- King Side: King -> G (FileG = 6), Rook -> F (FileF = 5)
              -- Queen Side: King -> C (FileC = 2), Rook -> D (FileD = 3)
              kTarget = if isKingSide then Square FileG rank else Square FileC rank
              rTarget = if isKingSide then Square FileF rank else Square FileD rank

              kPiece = Base.pieceAt b (toSquare k)
              rPiece = Base.pieceAt b (toSquare r)

              b1 = Base.removePieceAt b (toSquare k)
              b2 = Base.removePieceAt b1 (toSquare r)

              b3 = case kPiece of
                     Just p -> Base.putPiece b2 (toSquare kTarget) p
                     Nothing -> b2
              b4 = case rPiece of
                     Just p -> Base.putPiece b3 (toSquare rTarget) p
                     Nothing -> b3
          in b4"""

new_apply = """applyMoveBase :: forall c. KnownColor c => Move c -> Base.Board -> Base.Board
applyMoveBase (Move gm) b =
    let c = toColor (colorVal @c)
        oppC = Base.oppositeColor c
        tag = MGI.getTag gm
        f = fromTSquare (MGI.getFrom gm)
        t = fromTSquare (MGI.getTo gm)
        pt = fromTPieceType (MGI.getP1 gm)
        cap = fromTPieceType (MGI.getP2 gm)
    in
       if tag == MGI.tagQuiet then
          Base.unsafeMovePiece b (toSquare f) (toSquare t) c (toPieceType pt)

       else if tag == MGI.tagCapture then
          let b1 = Base.unsafeRemovePiece b (toSquare t) oppC (toPieceType cap)
          in Base.unsafeMovePiece b1 (toSquare f) (toSquare t) c (toPieceType pt)

       else if tag == MGI.tagPromotion then
          let b1 = Base.unsafeRemovePiece b (toSquare f) c T.Pawn
              promoPiece = T.Piece c (toPieceType pt)
          in Base.unsafePutPiece b1 (toSquare t) promoPiece

       else if tag == MGI.tagPromotionCapture then
          let b1 = Base.unsafeRemovePiece b (toSquare f) c T.Pawn
              b2 = Base.unsafeRemovePiece b1 (toSquare t) oppC (toPieceType cap)
              promoPiece = T.Piece c (toPieceType pt)
          in Base.unsafePutPiece b2 (toSquare t) promoPiece

       else if tag == MGI.tagCastling then
          let b1 = Base.unsafeMovePiece b (toSquare f) (toSquare t) c T.King
              (rf, rt) = getCastlingRookMove f t
          in Base.unsafeMovePiece b1 (toSquare rf) (toSquare rt) c T.Rook

       else if tag == MGI.tagEnPassant then
          let capSq = getEpCapturedSquare f t
              b1 = Base.unsafeRemovePiece b (toSquare capSq) oppC T.Pawn
          in Base.unsafeMovePiece b1 (toSquare f) (toSquare t) c T.Pawn

       else if tag == MGI.tagDrop then
          let dropPiece = T.Piece c (toPieceType pt)
          in Base.putPiece b (toSquare t) dropPiece

       else if tag == MGI.tagCastling960 then
          let
              (Square kf kr) = f
              (Square rf _) = t
              isKingSide = fromEnum rf > fromEnum kf
              rank = kr

              -- Target Files
              -- King Side: King -> G (FileG = 6), Rook -> F (FileF = 5)
              -- Queen Side: King -> C (FileC = 2), Rook -> D (FileD = 3)
              kTarget = if isKingSide then Square FileG rank else Square FileC rank
              rTarget = if isKingSide then Square FileF rank else Square FileD rank

              kPiece = Base.pieceAt b (toSquare f)
              rPiece = Base.pieceAt b (toSquare t)

              b1 = Base.removePieceAt b (toSquare f)
              b2 = Base.removePieceAt b1 (toSquare t)

              b3 = case kPiece of
                     Just p -> Base.putPiece b2 (toSquare kTarget) p
                     Nothing -> b2
              b4 = case rPiece of
                     Just p -> Base.putPiece b3 (toSquare rTarget) p
                     Nothing -> b3
          in b4
       else b"""

if old_apply in code:
    code = code.replace(old_apply, new_apply)
    with open("src/Chess/Core/Rules/Common.hs", "w") as f:
        f.write(code)
    print("Patched!")
else:
    print("Could not find old applyMoveBase")
