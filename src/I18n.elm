module I18n exposing (Language(..), Translation, languageToString, stringToLanguage, tierName, translations)

import Rating


type alias Translation =
    { welcome : String
    , description : String
    , playWithFriend : String
    , playWithBot : String
    , playOnline : String
    , searching : String
    , chooseDifficulty : String
    , easy : String
    , medium : String
    , hard : String
    , elite : String
    , back : String
    , backToMenu : String
    , playingWithFriend : String
    , playingWithBot : String -> String
    , playingOnline : String
    , humanStarts : String
    , botStarts : String
    , randomStarts : String
    , playForMe : String
    , playerXTurn : String
    , playerOTurn : String
    , playerXWins : String
    , playerOWins : String
    , rulesTitle : String
    , rulesText : String
    , close : String
    , yourTurn : String
    , enemyTurn : String
    , waitingForOpponent : String
    , abandon : String
    , confirmAbandon : String
    , cancelAbandon : String
    , draw : String
    , youWon : String
    , youLost : String
    , startTutorial : String
    , nextStep : String
    , tutorialBasicMove : String
    , tutorialBoardSelection : String
    , tutorialWinningSmall : String
    , tutorialFreeChoice : String
    , tutorialWinningBig : String
    , tutorialComplete : String
    , tutorialTitle : String
    , playerX : String
    , playerO : String
    , playingTutorial : String
    , loginTitle : String
    , passwordLabel : String
    , logoutButton : String
    , leaderboardTitle : String
    , opponentAway : String
    , youTag : String
    , gameOver : String
    , opponentResigned : String
    , opponentTimedOut : String
    , youTimedOut : String
    , promoted : String
    , playAgain : String
    , tierUnranked : String
    , tierBronze : String
    , tierSilver : String
    , tierGold : String
    , tierPlatinum : String
    , tierDiamond : String
    , tierMaster : String
    , pushPromptTitle : String
    , pushPromptBody : String
    , pushPromptYes : String
    , pushPromptLater : String
    , gameAborted : String
    , gameAbortedNote : String
    , challengeFriend : String
    , friends : String
    , searchPlayer : String
    , playersFound : String
    , nobodyFound : String
    , noFriendsYet : String
    , youFollow : String
    , followYou : String
    , presenceOnline : String
    , presencePlaying : String
    , presenceAway : String
    , follow : String
    , unfollow : String
    , invite : String
    , invitedTitle : String
    , invitedWait : String
    , invitesYou : String
    , acceptInvite : String
    , declineInvite : String
    , inviteDeclined : String
    , challengeTitle : String
    , challengeExplain : String
    , challengeShare : String
    , challengeCopied : String
    , challengeJoining : String
    , challengeWaiting : String
    , challengeExpired : String
    , challengeBusy : String
    , challengeAgain : String
    , challengeShareText : String
    , casualGame : String
    , errorNameTaken : String
    , errorBadName : String
    , errorBadPassword : String
    , errorWrongCredentials : String
    , errorLocked : String
    , errorBusy : String
    , errorAlreadySignedIn : String
    , errorNotSignedIn : String
    , errorAppleFailed : String
    , errorOtherApple : String
    , errorAppleElsewhere : String
    , appleContinue : String
    , appleHint : String
    , appleLink : String
    , appleLinked : String
    , appleHaveAccount : String
    , achievements : String
    , appleLoginHint : String
    , setPasswordHint : String
    , setPasswordButton : String
    , deleteWithApple : String
    , deleteNeedsApple : String
    , accountTitle : String
    , pseudoLabel : String
    , pseudoOrEmailLabel : String
    , save : String
    , changePseudo : String
    , deleteAccountWarning : String
    , deleteAccount : String
    , signedInNote : String
    , guestNote : String
    , createAccount : String
    , showPassword : String
    , hidePassword : String
    , createAccountHint : String
    , loginHint : String
    , at : String
    , provisionalNote : String
    , gamesPlayed : String
    , gamePlayed : String
    , ratingCurve : String
    , curveLater : String
    , againstYou : String
    , winsShort : String
    , drawsShort : String
    , lossesShort : String
    , level : String
    , levelUp : String
    , inLeaderboard : String
    , leaderboardHowTo : String
    , reportPlayer : String
    , reportWhy : String
    , reportOffensiveName : String
    , reportCheating : String
    , reportOther : String
    , reportThanks : String
    , blockPlayer : String
    , unblockPlayer : String
    , blockExplain : String
    , blockedPlayers : String
    , myGames : String
    , noGamesYet : String
    , gameWon : String
    , gameLost : String
    , gameDrawn : String
    , friendlyShort : String
    , deletedPlayer : String
    , justNow : String
    , minutesAgo : Int -> String
    , hoursAgo : Int -> String
    , daysAgo : Int -> String
    , monthsAgo : Int -> String
    , watchAgain : String
    , youResigned : String
    , moveCount : Int -> Int -> String
    , replayMissing : String
    , replayFirst : String
    , replayPrevious : String
    , replayPlay : String
    , replayPause : String
    , replayNext : String
    , replayLast : String
    , privacyLink : String
    , supportLink : String
    , feedbackLink : String
    , feedbackTitle : String
    , feedbackHint : String
    , feedbackDraw : String
    , feedbackUndo : String
    , feedbackPlaceholder : String
    , feedbackSend : String
    , feedbackCancel : String
    , feedbackThanks : String
    , updateTitle : String
    , updateBody : String
    , updateButton : String
    , updateLater : String
    , tournament : String
    , tournamentAt : String -> String
    , tournamentOf : String -> String
    , tournamentHour : Int -> Int -> String
    , tournamentEndsIn : Int -> String
    , tournamentStartsIn : Int -> String
    , tournamentPlayers : Int -> String
    , tournamentSigned : Int -> String
    , tournamentRule : String
    , tournamentFireRule : String
    , tournamentRated : String
    , tournamentPlay : String
    , tournamentStop : String
    , tournamentClosing : String -> String
    , tournamentJoin : String
    , tournamentIn : String -> String
    , tournamentInPush : String
    , tournamentRemind : String
    , tournamentCall : String
    , tournamentPlace : Int -> Int -> String
    , tournamentOnFire : String
    , tournamentPrevious : String -> String
    , tournamentMedals : String
    , tournamentScored : Int -> String
    , tournamentTooLate : String
    , tournamentNext : String
    , tournamentSee : String
    , tournamentJoinNow : String
    , tournamentSoon : String
    , tournamentOver : String -> Int -> Int -> String
    }


translations : Language -> Translation
translations lang =
    case lang of
        FR ->
            { welcome = "Ultimate Morpion"
            , description = "Un jeu de morpion dans un morpion"
            , playWithFriend = "Jouer hors ligne avec un ami"
            , playWithBot = "Jouer contre un bot"
            , playOnline = "Jouer"
            , playingTutorial = "Mode : Tutoriel"
            , searching = "Recherche d'un adversaire"
            , chooseDifficulty = "Choisis la difficulté"
            , easy = "Facile"
            , medium = "Moyen"
            , hard = "Difficile"
            , elite = "Elite"
            , back = "Retour"
            , backToMenu = "Retour au menu"
            , playingWithFriend = "Mode : Jeu avec un ami"
            , playingWithBot = \difficulty -> "Mode : Jeu contre le bot (" ++ difficulty ++ ")"
            , playingOnline = "Mode : Jeu en ligne"
            , humanStarts = "Tu commences"
            , botStarts = "Le bot commence"
            , randomStarts = "🎲"
            , playForMe = "Jouer pour moi"
            , playerXTurn = "Tour du joueur X"
            , playerOTurn = "Tour du joueur O"
            , playerXWins = "Joueur X gagne !"
            , playerOWins = "Joueur O gagne !"
            , rulesTitle = "Règles du jeu"
            , rulesText = "L'Ultimate Morpion, c'est le morpion classique en neuf fois plus malin.\n\nLe plateau est fait de 9 petits morpions. Pour gagner, il faut remporter 3 petits morpions alignés (en ligne, en colonne ou en diagonale).\n\nQuand tu joues dans une case d'un petit morpion, ton adversaire doit jouer son coup suivant dans le petit morpion qui correspond. Par exemple, si tu joues dans la case en haut à droite d'un petit morpion, ton adversaire doit jouer dans le petit morpion en haut à droite.\n\nSi tu envoies ton adversaire dans un morpion déjà gagné ou plein (match nul), il peut jouer dans n'importe quel petit morpion encore ouvert.\n\nPour gagner un petit morpion, aligne 3 de tes symboles dedans, comme au morpion classique."
            , close = "Fermer"
            , yourTurn = "À toi de jouer !"
            , enemyTurn = "Tour de l'adversaire..."
            , waitingForOpponent = "En attente d'un adversaire..."
            , abandon = "Abandonner"
            , confirmAbandon = "Confirmer l'abandon"
            , cancelAbandon = "Annuler"
            , draw = "Match nul !"
            , youWon = "Tu as gagné ! 🎉"
            , youLost = "Tu as perdu ! 😢"
            , startTutorial = "Commencer le tutoriel"
            , nextStep = "Suivant"
            , tutorialBasicMove = "Pour commencer, tu joues avec les X. Place ton symbole dans la case en haut à droite du morpion central. C'est là que tout commence !"
            , tutorialBoardSelection = "Bien joué ! Voici la règle principale : ton adversaire doit jouer dans le petit morpion qui correspond à la case de ton dernier coup. Comme tu as joué dans la case en haut à droite, il devra jouer dans le petit morpion en haut à droite (en vert)."
            , tutorialWinningSmall = "Pour gagner un petit morpion, aligne trois symboles comme au morpion classique. Touche la case du milieu pour gagner ce petit morpion !"
            , tutorialFreeChoice = "Excellent ! Tu as gagné le morpion central. Comme ton dernier coup était au centre et que ce morpion est terminé, ton adversaire peut jouer dans n'importe quel morpion encore ouvert !"
            , tutorialWinningBig = "Pour gagner la partie, il faut gagner trois petits morpions alignés sur le grand plateau. "
            , tutorialComplete = "Bravo ! Tu connais maintenant les règles de l'Ultimate Morpion. Prêt à relever le défi ?"
            , tutorialTitle = "Mode : Tutoriel"
            , playerX = "Joueur X"
            , playerO = "Joueur O"
            , loginTitle = "Se connecter"
            , passwordLabel = "Mot de passe"
            , logoutButton = "Se déconnecter"
            , leaderboardTitle = "Classement"
            , opponentAway = "(reconnexion…)"
            , youTag = "(toi)"
            , gameOver = "Partie terminée"
            , opponentResigned = "Ton adversaire a abandonné"
            , opponentTimedOut = "Ton adversaire n'a pas joué à temps"
            , youTimedOut = "Tu n'as pas joué à temps"
            , promoted = "Promu"
            , playAgain = "Rejouer"
            , tierUnranked = "Non classé"
            , tierBronze = "Bronze"
            , tierSilver = "Argent"
            , tierGold = "Or"
            , tierPlatinum = "Platine"
            , tierDiamond = "Diamant"
            , tierMaster = "Maître"
            , pushPromptTitle = "Être prévenu ?"
            , pushPromptBody = "Une notification quand c'est ton tour et que ton adversaire t'attend, et de temps en temps pour défendre ton classement. Rien d'autre."
            , pushPromptYes = "Oui"
            , pushPromptLater = "Plus tard"
            , gameAborted = "Partie annulée"
            , gameAbortedNote = "Abandon avant le 4e coup : rien ne change au classement."
            , challengeFriend = "Défier un ami"
            , friends = "Amis"
            , searchPlayer = "Chercher un joueur"
            , playersFound = "Joueurs trouvés"
            , nobodyFound = "Personne à ce nom."
            , noFriendsYet = "Tu ne suis personne pour l'instant. Cherche un pseudo, ou touche le nom d'un adversaire, puis « Suivre »."
            , youFollow = "Tu suis"
            , followYou = "Te suivent"
            , presenceOnline = "en ligne"
            , presencePlaying = "en partie"
            , presenceAway = "absent"
            , follow = "Suivre"
            , unfollow = "Ne plus suivre"
            , invite = "Défier"
            , invitedTitle = "Défi envoyé"
            , invitedWait = "On attend sa réponse. Reste dans le jeu, la partie démarre toute seule."
            , invitesYou = "te défie !"
            , acceptInvite = "Jouer"
            , declineInvite = "Pas maintenant"
            , inviteDeclined = "Pas dispo pour jouer maintenant."
            , challengeTitle = "Défie un ami"
            , challengeExplain = "Envoie-lui ce lien : la partie commence dès qu'il l'ouvre. Partie amicale, sans classement."
            , challengeShare = "Partager le lien"
            , challengeCopied = "Lien copié !"
            , challengeJoining = "Connexion à la partie…"
            , challengeWaiting = "On l'a prévenu : la partie commence dès qu'il revient dans le jeu."
            , challengeExpired = "Ce défi n'est plus valable. Demande un nouveau lien à ton ami."
            , challengeBusy = "Ton ami est en pleine partie. Réessaie dans un moment."
            , challengeAgain = "Nouveau défi"
            , challengeShareText = "Viens jouer à Ultimate Morpion contre moi !"
            , casualGame = "Partie amicale, sans classement"
            , errorNameTaken = "Ce pseudo est déjà pris"
            , errorBadName = "Pseudo de 3 à 16 caractères : lettres, chiffres, espace, . - _"
            , errorBadPassword = "Mot de passe de 6 caractères minimum"
            , errorWrongCredentials = "Pseudo ou mot de passe incorrect"
            , errorLocked = "Trop d'essais, réessaie dans une minute"
            , errorBusy = "Termine d'abord ta partie ou ta recherche"
            , errorAlreadySignedIn = "Tu es déjà connecté"
            , errorNotSignedIn = "Tu n'es pas connecté"
            , errorAppleFailed = "La connexion avec Apple n'a pas marché, réessaie"
            , errorOtherApple = "Ce compte est relié à un autre identifiant Apple"
            , errorAppleElsewhere = "Cet identifiant Apple est relié à un autre compte : déconnecte-toi puis continue avec Apple"
            , appleContinue = "Continuer avec Apple"
            , appleHint = "Ton profil invité, classement compris, devient ton compte. Le même sur tous tes appareils Apple. Déjà un compte ? Connecte-toi en dessous, puis relie Apple dans ton profil."
            , appleLink = "Relier à mon identifiant Apple"
            , appleLinked = "Relié à ton identifiant Apple"
            , appleHaveAccount = "J'ai déjà un compte"
            , achievements = "Mes succès"
            , appleLoginHint = "Connecte-toi à ton compte : ton identifiant Apple passe dessus, et ce profil vide disparaît."
            , setPasswordHint = "Choisis un mot de passe pour te connecter aussi sur le site et sur Android."
            , setPasswordButton = "Choisir ce mot de passe"
            , deleteWithApple = "Supprimer avec Apple"
            , deleteNeedsApple = "Ouvre l'appli iPhone pour supprimer ce compte, ou choisis d'abord un mot de passe."
            , accountTitle = "Mon profil"
            , pseudoLabel = "Pseudo"
            , pseudoOrEmailLabel = "Pseudo (ou e-mail d'un ancien compte)"
            , save = "Enregistrer"
            , changePseudo = "Changer de pseudo"
            , deleteAccountWarning = "Ton compte, ton classement et ton historique seront effacés pour de bon."
            , deleteAccount = "Supprimer mon compte"
            , signedInNote = "Ton classement te suit sur tous tes appareils."
            , guestNote = "Tu joues en invité sur cet appareil. Crée un compte pour garder ton classement partout."
            , createAccount = "Créer un compte"
            , showPassword = "Afficher"
            , hidePassword = "Masquer"
            , createAccountHint = "Ton profil invité, classement compris, devient ton compte."
            , loginHint = "La progression de l'invité sur cet appareil sera remplacée par celle du compte."
            , at = "à"
            , provisionalNote = "Le « ? » part après une dizaine de parties"
            , gamesPlayed = "parties"
            , gamePlayed = "partie"
            , ratingCurve = "Classement"
            , curveLater = "La courbe commence à la prochaine partie classée."
            , againstYou = "Toi contre ce joueur : "
            , winsShort = "V"
            , drawsShort = "N"
            , lossesShort = "D"
            , level = "Niveau"
            , levelUp = "Niveau gagné !"
            , inLeaderboard = "au classement"
            , leaderboardHowTo = "Joue 5 parties en ligne pour entrer au classement"
            , reportPlayer = "Signaler"
            , reportWhy = "Pourquoi le signaler ?"
            , reportOffensiveName = "Pseudo offensant"
            , reportCheating = "Triche"
            , reportOther = "Autre"
            , reportThanks = "Merci, c'est signalé. On regarde chaque signalement."
            , blockPlayer = "Bloquer"
            , unblockPlayer = "Débloquer"
            , blockExplain = "Bloqué : tu ne tomberas plus contre ce joueur en ligne."
            , blockedPlayers = "Joueurs bloqués"
            , myGames = "Mes parties"
            , noGamesYet = "Aucune partie pour l'instant. Joue en ligne, et tu pourras revoir tes parties ici."
            , gameWon = "Gagné"
            , gameLost = "Perdu"
            , gameDrawn = "Nul"
            , friendlyShort = "amicale"
            , deletedPlayer = "Joueur supprimé"
            , justNow = "à l'instant"
            , minutesAgo = \n -> "il y a " ++ String.fromInt n ++ " min"
            , hoursAgo = \n -> "il y a " ++ String.fromInt n ++ " h"
            , daysAgo = \n -> "il y a " ++ String.fromInt n ++ " j"
            , monthsAgo = \n -> "il y a " ++ String.fromInt n ++ " mois"
            , watchAgain = "Revoir la partie"
            , youResigned = "Tu as abandonné"
            , moveCount = \move total -> "Coup " ++ String.fromInt move ++ " / " ++ String.fromInt total
            , replayMissing = "Cette partie n'est plus disponible."
            , replayFirst = "Aller au début"
            , replayPrevious = "Coup précédent"
            , replayPlay = "Lecture"
            , replayPause = "Pause"
            , replayNext = "Coup suivant"
            , replayLast = "Aller à la fin"
            , privacyLink = "Confidentialité"
            , supportLink = "Aide et contact"
            , feedbackLink = "Signaler un problème"
            , feedbackTitle = "Signaler un problème"
            , feedbackHint = "Qu'est-ce qui ne va pas ? Une capture de l'écran et la version de l'appli partent avec."
            , feedbackDraw = "Dessine sur la capture pour montrer ce qui ne va pas"
            , feedbackUndo = "↶ Effacer le dernier trait"
            , feedbackPlaceholder = "Décris le problème…"
            , feedbackSend = "Envoyer"
            , feedbackCancel = "Annuler"
            , feedbackThanks = "Merci ! C'est envoyé."
            , updateTitle = "Nouvelle mise à jour"
            , updateBody = "L'application a une nouvelle mise à jour. Merci de mettre à jour."
            , updateButton = "Mettre à jour"
            , updateLater = "Plus tard"
            , tournament = "Tournoi"
            , tournamentAt = \hour -> "Tournoi à " ++ hour
            , tournamentOf = \hour -> "Tournoi de " ++ hour
            , tournamentHour = \hour minute -> String.fromInt hour ++ "h" ++ (if minute == 0 then "" else String.padLeft 2 '0' (String.fromInt minute))
            , tournamentEndsIn = \n -> "fin dans " ++ String.fromInt n ++ " min"
            , tournamentStartsIn = \n -> "dans " ++ (if n < 60 then String.fromInt n ++ " min" else String.fromInt (n // 60) ++ " h " ++ String.padLeft 2 '0' (String.fromInt (modBy 60 n)))
            , tournamentPlayers = \n -> String.fromInt n ++ (if n < 2 then " joueur" else " joueurs")
            , tournamentSigned = \n -> String.fromInt n ++ (if n < 2 then " inscrit" else " inscrits")
            , tournamentRule = "Pendant une heure, enchaîne les parties : 2 points la victoire, 1 le nul."
            , tournamentFireRule = "🔥 Deux victoires de suite : chaque partie compte double tant que tu gagnes !"
            , tournamentRated = "Ton classement est en jeu aussi."
            , tournamentPlay = "Jouer une partie"
            , tournamentStop = "Recherche… · Arrêter"
            , tournamentClosing = \hour -> "Dernières parties ! Le prochain tournoi commence à " ++ hour ++ "."
            , tournamentJoin = "Je participe"
            , tournamentIn = \hour -> "Tu es inscrit ! Rendez-vous à " ++ hour ++ "."
            , tournamentInPush = "Tu es inscrit ! On te prévient 10 minutes avant."
            , tournamentRemind = "Me prévenir 10 min avant"
            , tournamentCall = "Joue une partie pour entrer dans la course !"
            , tournamentPlace = \place players -> "Ta place : " ++ String.fromInt place ++ " sur " ++ String.fromInt players
            , tournamentOnFire = "🔥 Ta prochaine partie compte double !"
            , tournamentPrevious = \hour -> "Dernier tournoi (" ++ hour ++ ")"
            , tournamentMedals = "Tes médailles :"
            , tournamentScored = \n -> "+" ++ String.fromInt n ++ (if n < 2 then " point" else " points")
            , tournamentTooLate = "Finie après le tournoi : elle ne compte pas."
            , tournamentNext = "Partie suivante"
            , tournamentSee = "Voir le tournoi"
            , tournamentJoinNow = "Rejoindre le tournoi"
            , tournamentSoon = "Ton tournoi commence dans 10 minutes !"
            , tournamentOver = \hour place players -> "Tournoi de " ++ hour ++ " terminé : ta place " ++ String.fromInt place ++ " sur " ++ String.fromInt players
            }

        EN ->
            { welcome = "Ultimate Tic Tac Toe"
            , description = "A game of tic tac toe within tic tac toe"
            , playWithFriend = "Play offline with a friend"
            , playWithBot = "Play against a bot"
            , playOnline = "Play"
            , playingTutorial = "Mode: Tutorial"
            , searching = "Searching for opponent"
            , chooseDifficulty = "Choose difficulty"
            , easy = "Easy"
            , medium = "Medium"
            , hard = "Hard"
            , elite = "Elite"
            , back = "Back"
            , backToMenu = "Back to menu"
            , playingWithFriend = "Mode: Playing with friend"
            , playingWithBot = \difficulty -> "Mode: Playing against bot (" ++ difficulty ++ ")"
            , playingOnline = "Mode: Playing online"
            , humanStarts = "You start"
            , botStarts = "Bot starts"
            , randomStarts = "🎲"
            , playForMe = "Play for me"
            , playerXTurn = "Player X's turn"
            , playerOTurn = "Player O's turn"
            , playerXWins = "Player X wins!"
            , playerOWins = "Player O wins!"
            , rulesTitle = "Game Rules"
            , rulesText = "Ultimate Tic Tac Toe is an advanced version of the classic game.\n\nThe board consists of 9 small tic tac toe boards. To win, you need to win 3 small boards in a line (horizontally, vertically, or diagonally).\n\nWhen you play in a cell of a small board, your opponent must play their next move in the corresponding small board. For example, if you play in the top-right cell of any small board, your opponent must play in the top-right small board.\n\nIf you send your opponent to a board that's already won or full (drawn), they can play in any available small board.\n\nTo win a small board, get 3 of your marks in a line within that board, just like in regular Tic Tac Toe."
            , close = "Close"
            , yourTurn = "It's your turn!"
            , enemyTurn = "Opponent's turn..."
            , waitingForOpponent = "Waiting for opponent..."
            , abandon = "Forfeit"
            , confirmAbandon = "Confirm forfeit"
            , cancelAbandon = "Cancel"
            , draw = "It's a draw!"
            , youWon = "You won! 🎉"
            , youLost = "You lost! 😢"
            , startTutorial = "Start Tutorial"
            , nextStep = "Next"
            , tutorialBasicMove = "To start, you play as X. Place your mark in the top-right cell of the center board. That's where it all begins!"
            , tutorialBoardSelection = "Excellent! Here's the main rule: your opponent must play in the small board that corresponds to the position of your last move. Since you played in the top-right cell, your opponent must play in the top-right small board (highlighted in green)."
            , tutorialWinningSmall = "To win a small board, get three marks in a line just like in regular Tic Tac Toe. Click the middle cell to win this small board!"
            , tutorialFreeChoice = "Excellent! You've won the center board. Since your last move was in the center and this board is now complete, your opponent can play in any unfinished board!"
            , tutorialWinningBig = "Well done! To win the game, you need to win three small boards in a line on the big board. Keep playing strategically!"
            , tutorialComplete = "Congratulations! You now master the basic rules of Ultimate Tic Tac Toe. Ready to take on the challenge?"
            , tutorialTitle = "Mode: Tutorial"
            , playerX = "Player X"
            , playerO = "Player O"
            , loginTitle = "Log in"
            , passwordLabel = "Password"
            , logoutButton = "Log out"
            , leaderboardTitle = "Leaderboard"
            , opponentAway = "(reconnecting…)"
            , youTag = "(you)"
            , gameOver = "Game over"
            , opponentResigned = "Your opponent resigned"
            , opponentTimedOut = "Your opponent ran out of time"
            , youTimedOut = "You ran out of time"
            , promoted = "Promoted"
            , playAgain = "Play again"
            , tierUnranked = "Unranked"
            , tierBronze = "Bronze"
            , tierSilver = "Silver"
            , tierGold = "Gold"
            , tierPlatinum = "Platinum"
            , tierDiamond = "Diamond"
            , tierMaster = "Master"
            , pushPromptTitle = "Get notified?"
            , pushPromptBody = "A notification when it's your turn and your opponent is waiting, and now and then to defend your rating. Nothing else."
            , pushPromptYes = "Yes"
            , pushPromptLater = "Not now"
            , gameAborted = "Game aborted"
            , gameAbortedNote = "Left before the 4th move: no rating change."
            , challengeFriend = "Challenge a friend"
            , friends = "Friends"
            , searchPlayer = "Find a player"
            , playersFound = "Players found"
            , nobodyFound = "Nobody by that name."
            , noFriendsYet = "You don't follow anyone yet. Search for a name, or tap an opponent's name, then \"Follow\"."
            , youFollow = "You follow"
            , followYou = "Following you"
            , presenceOnline = "online"
            , presencePlaying = "in a game"
            , presenceAway = "away"
            , follow = "Follow"
            , unfollow = "Unfollow"
            , invite = "Challenge"
            , invitedTitle = "Challenge sent"
            , invitedWait = "Waiting for an answer. Stay in the game: it starts by itself."
            , invitesYou = "challenges you!"
            , acceptInvite = "Play"
            , declineInvite = "Not now"
            , inviteDeclined = "Can't play right now."
            , challengeTitle = "Challenge a friend"
            , challengeExplain = "Send them this link: the game starts as soon as they open it. A friendly game, unrated."
            , challengeShare = "Share the link"
            , challengeCopied = "Link copied!"
            , challengeJoining = "Joining the game…"
            , challengeWaiting = "We told them: the game starts as soon as they're back in the game."
            , challengeExpired = "This challenge is no longer valid. Ask your friend for a new link."
            , challengeBusy = "Your friend is in a game right now. Try again in a moment."
            , challengeAgain = "New challenge"
            , challengeShareText = "Come and play Ultimate Morpion against me!"
            , casualGame = "Friendly game, unrated"
            , errorNameTaken = "This name is already taken"
            , errorBadName = "3 to 16 characters: letters, digits, space, . - _"
            , errorBadPassword = "Password needs at least 6 characters"
            , errorWrongCredentials = "Wrong name or password"
            , errorLocked = "Too many tries, try again in a minute"
            , errorBusy = "Finish your game or search first"
            , errorAlreadySignedIn = "You are already signed in"
            , errorNotSignedIn = "You are not signed in"
            , errorAppleFailed = "Signing in with Apple didn't work, try again"
            , errorOtherApple = "This account is linked to another Apple ID"
            , errorAppleElsewhere = "This Apple ID belongs to another account: log out, then continue with Apple"
            , appleContinue = "Continue with Apple"
            , appleHint = "Your guest profile, rating included, becomes your account. The same on all your Apple devices. Already have an account? Log in below, then link Apple in your profile."
            , appleLink = "Link my Apple ID"
            , appleLinked = "Linked to your Apple ID"
            , appleHaveAccount = "I already have an account"
            , achievements = "My achievements"
            , appleLoginHint = "Log in to your account: your Apple ID moves to it, and this empty profile goes away."
            , setPasswordHint = "Choose a password to sign in on the website and on Android too."
            , setPasswordButton = "Choose this password"
            , deleteWithApple = "Delete with Apple"
            , deleteNeedsApple = "Open the iPhone app to delete this account, or choose a password first."
            , accountTitle = "My profile"
            , pseudoLabel = "Name"
            , pseudoOrEmailLabel = "Name (or e-mail of an old account)"
            , save = "Save"
            , changePseudo = "Change name"
            , deleteAccountWarning = "Your account, rating and history will be erased for good."
            , deleteAccount = "Delete my account"
            , signedInNote = "Your rating follows you on all your devices."
            , guestNote = "You play as a guest on this device. Create an account to keep your rating everywhere."
            , createAccount = "Create account"
            , showPassword = "Show"
            , hidePassword = "Hide"
            , createAccountHint = "Your guest profile, rating included, becomes your account."
            , loginHint = "This device's guest progress will be replaced by the account's."
            , at = "at"
            , provisionalNote = "The “?” goes away after about ten games"
            , gamesPlayed = "games"
            , gamePlayed = "game"
            , ratingCurve = "Rating"
            , curveLater = "The curve starts with the next rated game."
            , againstYou = "You against this player: "
            , winsShort = "W"
            , drawsShort = "D"
            , lossesShort = "L"
            , level = "Level"
            , levelUp = "Level up!"
            , inLeaderboard = "on the leaderboard"
            , leaderboardHowTo = "Play 5 online games to enter the leaderboard"
            , reportPlayer = "Report"
            , reportWhy = "Why report this player?"
            , reportOffensiveName = "Offensive name"
            , reportCheating = "Cheating"
            , reportOther = "Other"
            , reportThanks = "Thanks, it's reported. We look at every report."
            , blockPlayer = "Block"
            , unblockPlayer = "Unblock"
            , blockExplain = "Blocked: you won't be matched with this player online again."
            , blockedPlayers = "Blocked players"
            , myGames = "My games"
            , noGamesYet = "No games yet. Play online, and you can watch your games again here."
            , gameWon = "Won"
            , gameLost = "Lost"
            , gameDrawn = "Draw"
            , friendlyShort = "friendly"
            , deletedPlayer = "Deleted player"
            , justNow = "just now"
            , minutesAgo = \n -> String.fromInt n ++ " min ago"
            , hoursAgo = \n -> String.fromInt n ++ " h ago"
            , daysAgo = \n -> String.fromInt n ++ " d ago"
            , monthsAgo = \n -> String.fromInt n ++ " mo ago"
            , watchAgain = "Watch the game again"
            , youResigned = "You resigned"
            , moveCount = \move total -> "Move " ++ String.fromInt move ++ " / " ++ String.fromInt total
            , replayMissing = "This game is no longer available."
            , replayFirst = "Go to the start"
            , replayPrevious = "Previous move"
            , replayPlay = "Play"
            , replayPause = "Pause"
            , replayNext = "Next move"
            , replayLast = "Go to the end"
            , privacyLink = "Privacy"
            , supportLink = "Help & contact"
            , feedbackLink = "Report a problem"
            , feedbackTitle = "Report a problem"
            , feedbackHint = "What went wrong? A picture of the screen and the app's version go with it."
            , feedbackDraw = "Draw on the screenshot to show what's wrong"
            , feedbackUndo = "↶ Undo the last stroke"
            , feedbackPlaceholder = "Describe the problem…"
            , feedbackSend = "Send"
            , feedbackCancel = "Cancel"
            , feedbackThanks = "Thanks! It's sent."
            , updateTitle = "New update"
            , updateBody = "The app has a new update. Please update."
            , updateButton = "Update"
            , updateLater = "Later"
            , tournament = "Tournament"
            , tournamentAt = \hour -> "Tournament at " ++ hour
            , tournamentOf = \hour -> hour ++ " tournament"
            , tournamentHour = \hour minute -> String.fromInt (modBy 12 (hour + 11) + 1) ++ (if minute == 0 then "" else ":" ++ String.padLeft 2 '0' (String.fromInt minute)) ++ (if hour < 12 then " am" else " pm")
            , tournamentEndsIn = \n -> "ends in " ++ String.fromInt n ++ " min"
            , tournamentStartsIn = \n -> "in " ++ (if n < 60 then String.fromInt n ++ " min" else String.fromInt (n // 60) ++ " h " ++ String.padLeft 2 '0' (String.fromInt (modBy 60 n)))
            , tournamentPlayers = \n -> String.fromInt n ++ (if n == 1 then " player" else " players")
            , tournamentSigned = \n -> String.fromInt n ++ " signed up"
            , tournamentRule = "For an hour, play as many games as you like: a win 2 points, a draw 1."
            , tournamentFireRule = "🔥 Two wins in a row: every game counts double until you stop winning!"
            , tournamentRated = "Your rating is on the line too."
            , tournamentPlay = "Play a game"
            , tournamentStop = "Searching… · Stop"
            , tournamentClosing = \hour -> "Last games! The next tournament starts at " ++ hour ++ "."
            , tournamentJoin = "Count me in"
            , tournamentIn = \hour -> "You're in! See you at " ++ hour ++ "."
            , tournamentInPush = "You're in! We'll remind you 10 minutes before."
            , tournamentRemind = "Remind me 10 min before"
            , tournamentCall = "Play a game to join in!"
            , tournamentPlace = \place players -> "Your place: " ++ String.fromInt place ++ " of " ++ String.fromInt players
            , tournamentOnFire = "🔥 Your next game counts double!"
            , tournamentPrevious = \hour -> "Last tournament (" ++ hour ++ ")"
            , tournamentMedals = "Your medals:"
            , tournamentScored = \n -> "+" ++ String.fromInt n ++ (if n == 1 then " point" else " points")
            , tournamentTooLate = "It ended after the tournament: it doesn't count."
            , tournamentNext = "Next game"
            , tournamentSee = "See the tournament"
            , tournamentJoinNow = "Join the tournament"
            , tournamentSoon = "Your tournament starts in 10 minutes!"
            , tournamentOver = \hour place players -> hour ++ " tournament over: your place " ++ String.fromInt place ++ " of " ++ String.fromInt players
            }


type Language
    = FR
    | EN


languageToString : Language -> String
languageToString lang =
    case lang of
        FR ->
            "fr"

        EN ->
            "en"


stringToLanguage : String -> Language
stringToLanguage str =
    case str of
        "fr" ->
            FR

        "en" ->
            EN

        _ ->
            EN


tierName : Translation -> Rating.Tier -> String
tierName t tier =
    case tier of
        Rating.Unranked ->
            t.tierUnranked

        Rating.Bronze ->
            t.tierBronze

        Rating.Silver ->
            t.tierSilver

        Rating.Gold ->
            t.tierGold

        Rating.Platinum ->
            t.tierPlatinum

        Rating.Diamond ->
            t.tierDiamond

        Rating.Master ->
            t.tierMaster
