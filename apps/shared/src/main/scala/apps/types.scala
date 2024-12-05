package apps.app120

import cs214.webapp.UserId


// Événements déclenchés par les joueurs
enum Event:
  case SelectPiece(position: Position)       // Sélection d'une pièce
  case MovePiece(from: Position, to: Position) // Déplacement d'une pièce
  case PromotePiece(position: Position)       // Promotion d'une pièce en dame

// Position sur le plateau
case class Position(row: Int, col: Int)

// États possibles du jeu
enum GamePhase:
  case Ongoing                     // Partie en cours
  case Finished(winner: Option[UserId]) // Partie terminée (gagnant ou nul)

// État complet du jeu
case class State(
    board: Vector[Vector[Option[Piece]]], // Plateau (pièces ou vide)
    currentPlayer: UserId,                // Joueur actuel
    possibleMoves: Vector[Position],      // Coups possibles pour la pièce sélectionnée
    capturedPieces: Map[UserId, Int],     // Pièces capturées par chaque joueur
    phase: GamePhase                      // Phase actuelle du jeu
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
    board: Vector[Vector[Option[PieceView]]], // État projeté du plateau
    currentPlayer: UserId,                    // Joueur actuel
    possibleMoves: Vector[Position],          // Coups possibles pour la pièce sélectionnée
    phase: GamePhase,                         // Phase actuelle
    winner: Option[UserId]                    // Gagnant si la partie est terminée
)

// Vue d'une pièce
case class PieceView(
    pieceType: PieceType,
    isYours: Boolean // Indique si la pièce appartient au joueur actuel
)