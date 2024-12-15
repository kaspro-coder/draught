package apps.app120

import cs214.webapp.UserId


// Événements déclenchés par les joueurs
enum Event:
  case SelectPiece(position: Position)       // Sélection d'une pièce
  case MovePiece(from: Position, to: Position) // Déplacement d'une pièce
  case RestartGame
  case Surrender

// Position sur le plateau
case class Position(row: Int, col: Int)

// États possibles du jeu
enum GamePhase:
  case PieceSelection                   // Séléction de la pièce
  case MoveSelection                    // Pièce choisie
  case Finished(winner: UserId)
  

// État complet du jeu
case class State(
    board: Vector[Vector[Option[Piece]]], // Plateau (pièces ou vide)
    currentPlayer: UserId,                // Joueur actuel
    possibleMoves: Vector[Position],      // Coups possibles pour la pièce sélectionnée
    capturedPieces: Map[UserId, Int],     // Pièces capturées par chaque joueur
    phase: GamePhase,                     // Phase actuelle du jeu
    players : Seq[UserId],                // Liste des joueurs 
    timers: Map[UserId, Long]             // Horloges de chaque joueur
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
    currentPlayer: UserId,                // Joueur actuel
    possibleMoves: Vector[Position],      // Coups possibles
    players: Seq[UserId],                 // Liste des joueurs
    capturedPieces: Map[UserId, Int],     // Pièces capturées
    timers: Map[UserId, Long],
    winner: Option[UserId]

)

// Vue d'une pièce
case class PieceView(
    pieceType: PieceType,
    isYours: Boolean // Indique si la pièce appartient au joueur actuel
)