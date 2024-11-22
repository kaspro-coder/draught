# Team 120

## Team members

```
 - Agouzzal Ilyass - 377073, ilyass.agouzzal@epfl.ch
 - Kasbane Haytam - 378893, haytam.kasbane@epfl.ch
 - Samani Abdellah - 377669, abdellah.samani@epfl.ch
```
## Proposal
Draughts Web App

### User stories

As a player, I want to start a game against another player so that we can play draughts online in real time.
As a player, I want to see the game board update immediately after every move so that I can follow the game.
As a spectator, I want to join an ongoing game and view the moves in real time so that I can enjoy the game as it unfolds

### Requirements

Our draughts app will allow two players to play a game of draughts online, with moves displayed in real time on a shared virtual board. Key features include:

    Game Play:
    The app will render an 8x8 draughts board with interactive pieces.
    Players take turns moving pieces according to draughts rules (including capturing opponent pieces).
    The game will validate legal moves and automatically detect endgame states (e.g., one player winning or no valid moves remaining).

    Real-time Updates:
    Moves will be synchronized across clients using WebSockets for a seamless real-time experience.
    Spectators can view live games without interfering.

    Game History:
    A history panel will display the sequence of moves for review or analysis.

    Responsive Design:
    The interface will be optimized for desktop and mobile users, ensuring a smooth experience regardless of device.

### Roles

Samani Abdellah (Game Logic and Backend): Responsible for implementing the draughts game rules, move validation, and real-time synchronization.
Ilyass Aggouzzal (Frontend UI/UX): Designs the user interface, including the game board, lobby, and spectator views.
Kasbane Haytam (Integration and Testing): Focuses on integrating the backend with the frontend and ensuring the app is bug-free through rigorous testing.

### Mock-ups

![](mockups/app.png)
