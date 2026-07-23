{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE AllowAmbiguousTypes #-}

module Chess.Core.Rules.Common where

import Chess.Core.Rules.Class
import Chess.Core.Board.Internal
import Chess.Core.Game.Internal
import Chess.Core.Move.Internal

import qualified Chess.Types as T
import qualified Chess.Board.Base as Base
import qualified Chess.Board.GameState as GS
import qualified Chess.Board.MoveGen as MG
import qualified Chess.Board.Validation as Val
import qualified Chess.Board.MoveGen.Internal as MGI
import qualified Chess.Bitboard as BB
import Data.Bits (setBit, (.&.), (.|.), complement)
import qualified Data.Map as Map
import qualified Data.Vector as V

-- | Convert Core Color to Engine Color
toColor :: Color -> T.Color
toColor White = T.White
toColor Black = T.Black

-- | Convert Core Square to Engine Square
{-# INLINE toSquare #-}
toSquare :: Square -> T.Square
toSquare (Square f r) = T.Square (fromEnum r * 8 + fromEnum f)

-- | Convert Engine Square to Core Square
squaresVector :: V.Vector Square
squaresVector = V.generate 64 (\i -> Square (toEnum (i `mod` 8)) (toEnum (i `div` 8)))
{-# NOINLINE squaresVector #-}

fromSquare :: T.Square -> Square
fromSquare (T.Square i) = V.unsafeIndex squaresVector i

-- | Convert Core PieceType to Engine PieceType
toPieceType :: PieceType -> T.PieceType
toPieceType King   = T.King
toPieceType Queen  = T.Queen
toPieceType Rook   = T.Rook
toPieceType Bishop = T.Bishop
toPieceType Knight = T.Knight
toPieceType Pawn   = T.Pawn

-- | Convert Engine PieceType to Core PieceType
fromPieceType :: T.PieceType -> PieceType
fromPieceType T.King   = King
fromPieceType T.Queen  = Queen
fromPieceType T.Rook   = Rook
fromPieceType T.Bishop = Bishop
fromPieceType T.Knight = Knight
fromPieceType T.Pawn   = Pawn

-- | Convert Core Board to Engine Board
toBaseBoard :: Board -> Base.Board
toBaseBoard b = Base.computeScores $ Base.Board
  { Base.whitePawns   = wPawns
  , Base.blackPawns   = bPawns
  , Base.whiteKnights = wKnights
  , Base.blackKnights = bKnights
  , Base.whiteBishops = wBishops
  , Base.blackBishops = bBishops
  , Base.whiteRooks   = wRooks
  , Base.blackRooks   = bRooks
  , Base.whiteQueens  = wQueens
  , Base.blackQueens  = bQueens
  , Base.whiteKings   = wKings
  , Base.blackKings   = bKings
  , Base.occupiedWhite = wOcc
  , Base.occupiedBlack = bOcc
  , Base.occupiedTotal = wOcc .|. bOcc
  , Base.whiteDiagonal = wDiagonal
  , Base.whiteOrthogonal = wOrthogonal
  , Base.blackDiagonal = bDiagonal
  , Base.blackOrthogonal = bOrthogonal
  , Base.scoreWhite = 0
  , Base.scoreBlack = 0
  , Base.gamePhase = 0
  }
  where

    -- Helper to create bitboard from list of squares
    squaresToBB :: [Square] -> BB.Bitboard
    squaresToBB sqs = foldr (\s acc -> setBit acc (T.unSquare (toSquare s))) 0 sqs

    -- Extract squares for specific pieces
    -- Kings
    wKings = squaresToBB [whiteKing b]
    bKings = squaresToBB [blackKing b]

    -- Pawns
    wPawnSqs = [ Square f (toRank pr) | ((f, pr), c) <- Map.toList (pawns b), c == White ]
    bPawnSqs = [ Square f (toRank pr) | ((f, pr), c) <- Map.toList (pawns b), c == Black ]
    wPawns = squaresToBB wPawnSqs
    bPawns = squaresToBB bPawnSqs

    -- Major/Minor Pieces
    getSquaresWhite pt = [ sq | (sq, p) <- Map.toList (whitePieces b), pieceTypeMatches p pt ]
    getSquaresBlack pt = [ sq | (sq, p) <- Map.toList (blackPieces b), pieceTypeMatches p pt ]

    pieceTypeMatches :: MajorMinorPiece c -> PieceType -> Bool
    pieceTypeMatches MQueen Queen = True
    pieceTypeMatches MRook Rook = True
    pieceTypeMatches MBishop Bishop = True
    pieceTypeMatches MKnight Knight = True
    pieceTypeMatches _ _ = False

    wKnights = squaresToBB (getSquaresWhite Knight)
    bKnights = squaresToBB (getSquaresBlack Knight)
    wBishops = squaresToBB (getSquaresWhite Bishop)
    bBishops = squaresToBB (getSquaresBlack Bishop)
    wRooks   = squaresToBB (getSquaresWhite Rook)
    bRooks   = squaresToBB (getSquaresBlack Rook)
    wQueens  = squaresToBB (getSquaresWhite Queen)
    bQueens  = squaresToBB (getSquaresBlack Queen)

    wDiagonal = wBishops .|. wQueens
    wOrthogonal = wRooks .|. wQueens
    bDiagonal = bBishops .|. bQueens
    bOrthogonal = bRooks .|. bQueens

    wOcc = wPawns .|. wKnights .|. wBishops .|. wRooks .|. wQueens .|. wKings
    bOcc = bPawns .|. bKnights .|. bBishops .|. bRooks .|. bQueens .|. bKings

-- | Convert ActiveGame to Engine GameState
toGameState :: forall v c s. KnownColor c => ActiveGame v c s -> GS.GameState
toGameState ag = gameState ag

epRank :: Color -> Rank
epRank White = Rank6
epRank Black = Rank3

-- | Check if side `c` is in check.
isCheck :: Board -> Color -> Bool
isCheck b c = Val.isCheck (toBaseBoard b) (dummyGameState c)
  where
    dummyGameState col = GS.initialGameState { GS.turn = toColor col }

-- Generate Legal Moves
generateLegalMoves :: forall v c s. (KnownColor c, VariantMoveGen v) => ActiveGame v c s -> [Move c]
generateLegalMoves = generateMoves

toCoreMove :: MG.GenMove -> Move c
toCoreMove = Move

isCastlingMove :: T.Piece -> Square -> Square -> Bool
isCastlingMove p from to =
  T.pieceType p == T.King && abs (fromEnum (getFile from) - fromEnum (getFile to)) == 2

isEnPassantMove :: T.Piece -> Square -> Square -> Base.Board -> Bool
isEnPassantMove p from to b =
  T.pieceType p == T.Pawn &&
  getFile from /= getFile to &&
  case Base.pieceAt b (toSquare to) of
    Nothing -> True
    Just _ -> False

-- Helpers for Apply Move
getCastlingRookMove :: Square -> Square -> (Square, Square)
getCastlingRookMove (Square FileE Rank1) (Square FileG Rank1) = (Square FileH Rank1, Square FileF Rank1)
getCastlingRookMove (Square FileE Rank1) (Square FileC Rank1) = (Square FileA Rank1, Square FileD Rank1)
getCastlingRookMove (Square FileE Rank8) (Square FileG Rank8) = (Square FileH Rank8, Square FileF Rank8)
getCastlingRookMove (Square FileE Rank8) (Square FileC Rank8) = (Square FileA Rank8, Square FileD Rank8)
getCastlingRookMove f t = (f, t)

getEpCapturedSquare :: Square -> Square -> Square
getEpCapturedSquare (Square _ r1) (Square f2 _) = Square f2 r1

isDoublePush :: Square -> Square -> Bool
isDoublePush (Square _ Rank2) (Square _ Rank4) = True
isDoublePush (Square _ Rank7) (Square _ Rank5) = True
isDoublePush _ _ = False

getFile :: Square -> File
getFile (Square f _) = f

updateCastlingRights :: forall c. KnownColor c => GS.GameState -> Move c -> GS.GameState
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
     else gs2

-- Apply Move Helper (Base Board update)
applyMoveBase :: forall c. KnownColor c => Move c -> Base.Board -> Base.Board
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
       else b

-- Apply Move
-- Apply Move Helpers

setStatus :: SCheckStatus new -> ActiveGame v c old -> ActiveGame v c new
setStatus s ag = ActiveGame
  { internalBoard = internalBoard ag
  , gameState = gameState ag
  , variantState = variantState ag
  , checkStatus = s
  }

genericApplyMove :: forall v c s. (KnownColor c, KnownColor (Opposite c)) => Move c -> ActiveGame v c s -> GameTransition v (Opposite c)
genericApplyMove m@(Move gm) ag =
    let
        c = colorVal @c
        internalB = internalBoard ag
        internalB' = applyMoveBase m internalB
        gs = gameState ag
        gs3 = updateCastlingRights gs m

        tag = MGI.getTag gm
        pt = MGI.getP1 gm
        f = MGI.getFrom gm
        t = MGI.getTo gm

        isPawn = tag == MGI.tagEnPassant || tag == MGI.tagPromotion || tag == MGI.tagPromotionCapture || pt == T.Pawn

        newEP = if tag == MGI.tagQuiet && isPawn && isDoublePush (fromTSquare f) (fromTSquare t)
                then toSquare (Square (getFile (fromTSquare f)) (epRank (colorVal @(Opposite c))))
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
    in Transition nextAg

-- | Optimized generic execute Move for perft. Bypasses the expensive check for legal moves
-- because perft naturally handles 0 legal moves by returning an empty list at the next depth.
genericPerftExecuteMove :: forall v c s. (KnownColor c, KnownColor (Opposite c), VariantMoveApply v) => Move c -> ActiveGame v c s -> MoveResult v (Opposite c)
genericPerftExecuteMove m ag =
  case applyMove m ag of
    Transition nextAg -> Continue (nextAg { checkStatus = SUnchecked })

-- | Classify post-move position status uniformly.
classifyPosition :: forall v c s'. (KnownColor c, KnownColor (Opposite c), VariantMoveGen v)
                 => ActiveGame v (Opposite c) s' -> Bool -> PositionStatus
classifyPosition nextAg checked =
    let hasMoves = if checked
                   then not (null (generateMoves (setStatus SChecked nextAg)))
                   else not (null (generateMoves (setStatus SSafe nextAg)))
        replies = if hasMoves then HasReplies else NoReplies
    in if checked then CheckedPos replies else SafePos replies

-- | Convert a PositionStatus into a standard MoveResult.
-- c represents the color of the player who made the move, so Opposite c is the next player.
statusToMoveResult :: forall v c s'. KnownColor c
                   => ActiveGame v (Opposite c) s' -> PositionStatus -> MoveResult v (Opposite c)
statusToMoveResult nextAg status = case status of
    CheckedPos HasReplies -> Continue (setStatus SChecked nextAg)
    CheckedPos NoReplies  -> Checkmate (Winner (colorVal @c))
    SafePos HasReplies    -> Continue (setStatus SSafe nextAg)
    SafePos NoReplies     -> Stalemate

genericExecuteMove :: forall v c s. (KnownColor c, KnownColor (Opposite c), VariantMoveApply v) => Move c -> ActiveGame v c s -> MoveResult v (Opposite c)
genericExecuteMove m@(Move gm) ag =
  case applyMove m ag of
    Transition nextAg ->
      let
         checked = MG.givesCheck (internalBoard ag) (toGameState ag) gm

         -- Use fast validation for standard chess
         -- Variants using genericExecuteMove might override generateMoves but not necessarily Val.hasLegalMoves.
         -- For generic parity with previous genericExecuteMove:
         hasMoves = Val.hasLegalMoves (internalBoard nextAg) (toGameState nextAg)
         replies = if hasMoves then HasReplies else NoReplies
         status = if checked then CheckedPos replies else SafePos replies
      in statusToMoveResult @v @c nextAg status

getAdjacentSquares :: Square -> [Square]
getAdjacentSquares (Square f r) =
  let fIdx = fromEnum f
      rIdx = fromEnum r
      adjs = [ (f', r') | f' <- [fIdx-1 .. fIdx+1], r' <- [rIdx-1 .. rIdx+1], (f', r') /= (fIdx, rIdx) ]
      valid (fx, rx) = fx >= 0 && fx <= 7 && rx >= 0 && rx <= 7
  in [ Square (toEnum fx) (toEnum rx) | (fx, rx) <- adjs, valid (fx, rx) ]
