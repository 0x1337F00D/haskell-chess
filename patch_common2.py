import re

with open("src/Chess/Core/Rules/Common.hs", "r") as f:
    code = f.read()

old_generic = """genericApplyMove :: forall v c s. (KnownColor c, KnownColor (Opposite c)) => Move c -> ActiveGame v c s -> GameTransition v (Opposite c)
genericApplyMove m ag =
    let
        c = colorVal @c
        internalB = internalBoard ag
        internalB' = applyMoveBase m internalB
        gs = gameState ag
        gs3 = updateCastlingRights gs m

        isPawn = case m of
                   QuietMove _ _ pt -> pt == Pawn
                   CaptureMove _ _ pt _ -> pt == Pawn
                   EnPassantMove _ _ -> True
                   PromotionMove _ _ _ -> True
                   PromotionCaptureMove _ _ _ _ -> True
                   DropMove pt _ -> pt == Pawn
                   _ -> False

        newEP = case m of
                  QuietMove f t _ ->
                    if isPawn && isDoublePush f t
                    then toSquare (Square (getFile f) (epRank (colorVal @(Opposite c))))
                    else T.NoSquare
                  _ -> T.NoSquare

        isCapture = case m of
                      CaptureMove {} -> True
                      PromotionCaptureMove {} -> True
                      EnPassantMove _ _ -> True
                      _ -> False

        newHMC = if isPawn || isCapture then 0 else GS.halfmoveClock gs + 1
        newFMN = GS.fullmoveNumber gs + (if c == Black then 1 else 0)

        newGS = gs3
          { GS.turn = toColor (colorVal @(Opposite c))
          , GS.epSquare = newEP
          , GS.halfmoveClock = newHMC
          , GS.fullmoveNumber = newFMN
          , GS.zobristHash = 0 -- Reset hash as we don't track it incrementally yet
          }

        nextAg = ActiveGame
          { internalBoard = internalB'
          , gameState = newGS
          , variantState = variantState ag
          , checkStatus = SUnchecked
          }
    in Transition nextAg"""

new_generic = """genericApplyMove :: forall v c s. (KnownColor c, KnownColor (Opposite c)) => Move c -> ActiveGame v c s -> GameTransition v (Opposite c)
genericApplyMove m@(Move gm) ag =
    let
        c = colorVal @c
        internalB = internalBoard ag
        internalB' = applyMoveBase m internalB
        gs = gameState ag
        gs3 = updateCastlingRights gs m

        tag = MGI.getTag gm
        pt = MGI.getP1 gm
        f = fromTSquare (MGI.getFrom gm)
        t = fromTSquare (MGI.getTo gm)

        isPawn = tag == MGI.tagEnPassant || tag == MGI.tagPromotion || tag == MGI.tagPromotionCapture || pt == T.Pawn

        newEP = if tag == MGI.tagQuiet && isPawn && isDoublePush f t
                then toSquare (Square (getFile f) (epRank (colorVal @(Opposite c))))
                else T.NoSquare

        isCapture = tag == MGI.tagCapture || tag == MGI.tagPromotionCapture || tag == MGI.tagEnPassant

        newHMC = if isPawn || isCapture then 0 else GS.halfmoveClock gs + 1
        newFMN = GS.fullmoveNumber gs + (if c == Black then 1 else 0)

        newGS = gs3
          { GS.turn = toColor (colorVal @(Opposite c))
          , GS.epSquare = newEP
          , GS.halfmoveClock = newHMC
          , GS.fullmoveNumber = newFMN
          , GS.zobristHash = 0 -- Reset hash as we don't track it incrementally yet
          }

        nextAg = ActiveGame
          { internalBoard = internalB'
          , gameState = newGS
          , variantState = variantState ag
          , checkStatus = SUnchecked
          }
    in Transition nextAg"""

if old_generic in code:
    code = code.replace(old_generic, new_generic)
    with open("src/Chess/Core/Rules/Common.hs", "w") as f:
        f.write(code)
    print("Patched!")
else:
    print("Could not find old genericApplyMove")
