# Ultimate Morpion: store listings (draft, nothing submitted)

Bundle / package: `app.charlon.morpion` (iOS and Android). Category: Games / Board (App Store: Games, Board +
Strategy). Free, no ads, no purchases. Privacy policy: https://morpion.lamdera.app/privacy.html
Support URL: https://morpion.lamdera.app/support.html (contact hello@charlon.dev). Marketing URL: https://morpion.lamdera.app
Copyright: 2026 Charles-André Assus.

As in Tamalou (tamalou-v2/godot/docs/PLATFORMS.md, "App Store page"; the Tamalou session's answer of 2026-12-06):
- The bots are never mentioned on the store pages; only the notes for Apple's reviewer say that computer players
  join when nobody else is waiting. No number of players is claimed.
- Age rating: every answer "no" (4+, PEGI 3 / IARC). No chat, no ads, no purchases, no gambling; the only text
  players choose is their pseudo (filtered, with Report and Block: guideline 1.2), answered "no" for
  user-generated content as Tamalou does.
- Free, every country but mainland China (a game needs a licence number there).
- Sending for review is Charles's call, every time until he says otherwise.

## App Store, fr-FR

**Nom** (30 max)
Ultimate Morpion

**Sous-titre** (30 max)
Le morpion, version stratège

**Texte promotionnel** (170 max)
Défie un ami avec un simple lien : la partie commence dès qu'il l'ouvre.

**Description**
Le morpion que tu connais, en neuf fois plus malin. Le plateau est fait de neuf petits morpions : la case où tu joues envoie ton adversaire dans le petit plateau correspondant. Gagne trois petits plateaux alignés pour remporter la partie.

Quatre façons de jouer :

• En ligne, classé : des adversaires de ton niveau en quelques secondes, 30 secondes par coup, un classement qui se précise partie après partie, des rangs à gravir et le tableau des meilleurs.
• Défier un ami : envoie un lien par WhatsApp ou Messages, la partie commence dès qu'il l'ouvre, même sans l'appli.
• Contre l'ordinateur : quatre niveaux, de Facile à Élite.
• À deux sur le même téléphone.

Un tutoriel apprend les règles en deux minutes. Pas d'inscription : tu joues tout de suite en invité, et un pseudo avec mot de passe garde ton classement sur un autre appareil. Une notification te prévient quand c'est ton tour.

Sans publicité, sans achat, sans pistage. Mode sombre, français et anglais.

**Mots-clés** (100 max)
morpion,tic tac toe,ultimate,stratégie,plateau,réflexion,deux joueurs,classement,duel,ami

## App Store, en-US

**Name**
Ultimate Morpion

**Subtitle**
Tic-tac-toe for strategists

**Promotional text**
Challenge a friend with a simple link: the game starts as soon as they open it.

**Description**
The tic-tac-toe you know, nine times smarter. The board is made of nine small games: the square you play sends your opponent to the matching small board. Win three small boards in a row to win the game.

Four ways to play:

• Online, ranked: opponents of your level in seconds, 30 seconds per move, a rating that settles game after game, ranks to climb and a leaderboard.
• Challenge a friend: send a link by WhatsApp or Messages, the game starts as soon as they open it, even without the app.
• Against the computer: four levels, from Easy to Elite.
• Two players on one phone.

A tutorial teaches the rules in two minutes. No sign-up: you play right away as a guest, and a pseudo with a password keeps your rating on another device. A notification tells you when it's your move.

No ads, no purchases, no tracking. Dark mode, English and French.

**Keywords**
tic tac toe,ultimate,noughts and crosses,strategy,board game,puzzle,two player,ranked,duel,friends

## Google Play

**Title** (30 max): Ultimate Morpion
**Short description** (80 max)
- en-US: Ultimate tic-tac-toe: ranked online games, a friend by link, or the computer.
- fr-FR : Le morpion en 9 plateaux : en ligne classé, contre un ami ou l'ordinateur.

**Full description**: the App Store description above, same text.

## Data (App Privacy / Data safety)

- Reports and blocks (since v48): a report keeps both pseudos, the reason and the date; blocks are kept with the
  player's profile. Apple: "Other User Content", App Functionality (Tamalou declares the same).

- No ads, no analytics, no third-party SDK collecting data.
- Collected only to run the game, linked to the player but not to their identity: a generated guest pseudo,
  rating and game history; optionally a pseudo of the player's choice and a salted password hash; the phone's
  notification token and language if notifications are allowed. No email, no name, no location, no contacts.
- Encrypted in transit (HTTPS/WSS). An account is deleted from "My profile"; an unused guest after 30 days.
- App Privacy (Apple): "Data Not Linked to You" is wrong because the rating is tied to the pseudo: declare
  "User ID" and "Gameplay content" (Other) as linked, used for App Functionality only, no tracking.

## Notes for Apple's reviewer (App Review Information > Notes)

Ultimate Morpion is ultimate tic-tac-toe. Online games need an internet connection.

No sign-in is needed: the game starts as a guest. On the home screen, tap Play (Jouer): you are matched with an opponent of your level, and computer players join within a few seconds when nobody else is waiting. "Play against a bot" plays the computer on the device (four levels). "Challenge a friend" makes a link; the game starts as soon as someone opens it, in the app or in a browser.

The rules and a tutorial are in the game: Game Rules, then Start Tutorial.

An account is optional (a pseudo and a password, no e-mail): tap the profile chip at the top of the home screen. It can be deleted in the app: My profile > Delete my account.

Player safety (Guideline 1.2): pseudos are checked against a list of offensive words by the server. Tapping another player's name (the opponent during a game, on the results screen, on the leaderboard) opens a card with Report (offensive name, cheating, other) and Block. A blocked player is never matched with you again; My profile lists blocked players, with Unblock. The developer reads every report and removes offending pseudos. My profile links to the privacy policy and to Help & contact.

Notifications are optional: your move in an online game while the app is in the background, a friend accepting your challenge, and an occasional reminder.

The game has no chat between players, no ads, no purchases and no third-party sign-in. French and English, switched with the FR / EN buttons at the top.

## Screenshots

`scripts/sentinelle/captures-store.mjs` -> `capacitor/store/screens/{iphone,android}/{fr,en}/`: iPhone 6.9" (1320 × 2868)
and Android phone (1080 × 2400): the home screen, a game against the computer, the challenge link, the leaderboard,
the rules. The real screens of the live game, no headline.
