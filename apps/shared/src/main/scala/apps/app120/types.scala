package apps.app120

import cs214.webapp.UserId


// Événements déclenchés par les joueurs
enum Event:
  case SelectPiece(position: Position)       // Sélection d'une pièce
  case MovePiece(from: Position, to: Position) // Déplacement d'une pièce

// Position sur le plateau
case class Position(row: Int, col: Int)

// États possibles du jeu
enum GamePhase:
  case PieceSelection                   // Séléction de la pièce
  case MoveSelection                    // Pièce choisie
  case Finished // Partie terminée (gagnant ou nul)

// État complet du jeu
case class State(
    board: Vector[Vector[Option[Piece]]], // Plateau (pièces ou vide)
    currentPlayer: UserId,                // Joueur actuel
    possibleMoves: Vector[Position],      // Coups possibles pour la pièce sélectionnée
    capturedPieces: Map[UserId, Int],     // Pièces capturées par chaque joueur
    phase: GamePhase,                      // Phase actuelle du jeu
    players : Seq[UserId]
)

// Types de pièce
enum PieceType:
  case Man    // Pion classique
  case King   // Dame

// Représentation d'une pièce
case class Piece(
    pieceType: PieceType,
    owner: UserId // Propriétaire de la pièce
)

// Vue personnalisée pour les joueurs
case class View(
    board: Vector[Vector[Option[Piece]]], // État projeté du plateau
    currentPlayer: UserId,                    // Joueur actuel
    possibleMoves: Vector[Position],
    players: Seq[UserId],
    capturedPieces: Map[UserId, Int] 

)

// Vue d'une pièce
case class PieceView(
    pieceType: PieceType,
    isYours: Boolean // Indique si la pièce appartient au joueur actuel
)