module Names exposing (isAcceptable, normalize, pseudo)

{-| Player pseudos that look typed by people: first names ("Léa", "Tom"),
handles with a birth year or a department ("julien92", "max_75"), gamer tags
("NightOwl", "xXsamXx"), a few Thai nicknames and players from elsewhere.

Used for the bots AND for every guest who hasn't picked a name, so nobody can
tell the two apart by name (as in Makhos and Tamalou). Never a word that
hints at a machine.

-}

import Random exposing (Generator)


pseudo : Generator String
pseudo =
    Random.weighted
        ( 18, pick firstNames |> Random.andThen casing )
        [ ( 18, Random.map2 (++) (pick firstNames |> Random.map (String.toLower >> stripAccents)) digits )
        , ( 10, handle )
        , ( 12, pick tags )
        , ( 8, Random.map2 (++) (pick tags) digits )
        , ( 8, pick thaiNicks |> Random.andThen casing )
        , ( 6, Random.map2 (++) (pick thaiNicks |> Random.map String.toLower) digits )
        , ( 10, pick worldNames )
        , ( 6, decorated )
        , ( 4, Random.map2 (\a b -> a ++ b) (pick firstNames) (pick initials) )
        ]
        |> Random.andThen identity
        |> Random.map (String.left 16)


{-| What a player may choose: 3 to 16 characters, letters (any script),
digits, spaces, dots, dashes and underscores, and no word that pretends to be
the game itself or a machine.
-}
isAcceptable : String -> Bool
isAcceptable raw =
    let
        name =
            normalize raw

        lower =
            String.toLower name

        length =
            String.length name
    in
    length
        >= 3
        && length
        <= 16
        && String.all allowedChar name
        && String.any (\c -> Char.isAlpha c || Char.toCode c > 127) name
        && not (List.any (\word -> String.contains word lower) forbidden)


{-| Trim and collapse inner spaces, so " Léa  B " is "Léa B".
-}
normalize : String -> String
normalize raw =
    String.words raw |> String.join " "


allowedChar : Char -> Bool
allowedChar c =
    Char.isAlphaNum c
        || List.member c [ ' ', '.', '-', '_' ]
        || Char.toCode c
        > 127


forbidden : List String
forbidden =
    [ "admin", "moderat", "morpion", "bot", "robot", "claude", "anthropic", "system", "official", "officiel", "staff", "support" ]
        ++ [ "fuck", "shit", "bitch", "nazi", "hitler", "salope", "connard", "encul", "negro", "nigg" ]
        ++ [ "jackoff", "jack_off", "jack.off", "cunt", "whore", "slut", "porn", "pussy", "rapist", "merde", "putain", "batard", "bâtard", "pédé", "fdp", "ntm" ]


casing : String -> Generator String
casing name =
    Random.weighted ( 70, name ) [ ( 25, String.toLower name ), ( 5, String.toUpper name ) ]


digits : Generator String
digits =
    Random.weighted
        ( 25, Random.int 1985 2012 |> Random.map String.fromInt )
        [ ( 25, Random.int 80 99 |> Random.map String.fromInt )
        , ( 20, Random.int 1 95 |> Random.map (\n -> String.padLeft 2 '0' (String.fromInt n)) )
        , ( 15, Random.int 1 999 |> Random.map String.fromInt )
        , ( 10, Random.constant "13" )
        , ( 5, Random.int 1 9 |> Random.map (\n -> String.repeat 3 (String.fromInt n)) )
        ]
        |> Random.andThen identity
        |> Random.map2 (++) (Random.weighted ( 75, "" ) [ ( 25, "_" ) ])


handle : Generator String
handle =
    Random.map3
        (\name sep tail -> String.toLower (stripAccents name) ++ sep ++ tail)
        (pick firstNames)
        (Random.weighted ( 45, "_" ) [ ( 30, "." ), ( 25, "" ) ])
        (Random.weighted
            ( 50, pick places )
            [ ( 50, pick lastNames |> Random.map (String.toLower >> stripAccents) ) ]
            |> Random.andThen identity
        )


decorated : Generator String
decorated =
    Random.map2
        (\style name ->
            case style of
                0 ->
                    "xX" ++ name ++ "Xx"

                1 ->
                    "the_" ++ String.toLower name

                2 ->
                    String.toLower name ++ "_gg"

                _ ->
                    "Mr" ++ name
        )
        (Random.int 0 3)
        (pick firstNames |> Random.map stripAccents)


pick : List String -> Generator String
pick list =
    case list of
        first :: rest ->
            Random.uniform first rest

        [] ->
            Random.constant "player"


stripAccents : String -> String
stripAccents =
    String.map
        (\c ->
            case c of
                'é' ->
                    'e'

                'è' ->
                    'e'

                'ê' ->
                    'e'

                'ë' ->
                    'e'

                'à' ->
                    'a'

                'â' ->
                    'a'

                'î' ->
                    'i'

                'ï' ->
                    'i'

                'ô' ->
                    'o'

                'ö' ->
                    'o'

                'ù' ->
                    'u'

                'û' ->
                    'u'

                'ü' ->
                    'u'

                'ç' ->
                    'c'

                'É' ->
                    'E'

                _ ->
                    c
        )


firstNames : List String
firstNames =
    [ "Léa", "Emma", "Chloé", "Manon", "Camille", "Inès", "Jade", "Louise", "Zoé", "Lina", "Sarah", "Julie", "Clara", "Alice", "Anaïs", "Margaux", "Pauline", "Lucie", "Elodie", "Marion", "Nina", "Océane", "Laura", "Mathilde", "Agathe", "Hugo", "Lucas", "Louis", "Nathan", "Théo", "Tom", "Enzo", "Jules", "Arthur", "Maxime", "Antoine", "Julien", "Nicolas", "Thomas", "Alex", "Romain", "Quentin", "Kevin", "Florian", "Baptiste", "Paul", "Victor", "Raphaël", "Adam", "Yanis", "Mehdi", "Karim", "Sofiane", "Samir", "Nora", "Yasmine", "Ben", "Sam", "Max", "Leo", "Jack", "Charlie", "Oscar", "Mia", "Lily", "Grace", "Emily", "Olivia", "Noah", "Liam", "Ethan", "Ryan", "Jake", "Kate", "Amy", "Sophie", "Anna", "Marco", "Luca", "Sofia", "Diego", "Pablo", "Lucia", "Carlos", "Elena", "Jonas", "Lena", "Felix", "Mila", "Erik", "Sven", "Kenji", "Yuki", "Hana", "Minh", "Linh", "Ravi", "Priya" ]


lastNames : List String
lastNames =
    [ "martin", "bernard", "dubois", "durand", "leroy", "moreau", "simon", "laurent", "michel", "garcia", "roux", "fournier", "girard", "bonnet", "dupont", "lambert", "fontaine", "rousseau", "blanc", "guerin", "smith", "jones", "brown", "miller", "rossi", "muller", "nguyen", "silva" ]


places : List String
places =
    [ "75", "92", "93", "94", "69", "13", "33", "31", "59", "44", "67", "06", "34", "35", "38", "lyon", "paris", "nantes", "lille", "bdx", "mtl", "qc", "bxl", "geneve", "london", "nyc", "bkk", "cnx" ]


tags : List String
tags =
    [ "NightOwl", "Pixel", "Shadow", "Blaze", "Nova", "Echo", "Ghost", "Kirby", "Pikachu", "Zelda", "Mario", "Sonic", "Panda", "Kiwi", "Mango", "Coco", "Choupi", "Doudou", "Loulou", "Titi", "Biscotte", "Chocapic", "Nutella", "Croissant", "Baguette", "Fromage", "Tartine", "Patate", "Cookie", "Muffin", "Pancake", "Taco", "Sushi", "Ramen", "Boba", "Matcha", "Latte", "Moka", "Caramel", "Vanille", "Cerise", "Fraise", "Banane", "Pomme", "Citron", "Peach", "Lemon", "Mint", "Ninja", "Samurai", "Viking", "Pirate", "Wizard", "Dragon", "Phoenix", "Tiger", "Lion", "Wolf", "Fox", "Bear", "Otter", "Koala", "Sloth", "Falcon", "Raven", "Comet", "Meteor", "Galaxy", "Cosmos", "Luna", "Sol", "Storm", "Thunder", "Frost", "Ember", "Spark", "Zen", "Yolo", "Gg", "Tictac", "Croix", "Rond", "Carré" ]


thaiNicks : List String
thaiNicks =
    [ "Beam", "Toey", "Bank", "Boss", "Ice", "Fern", "Mint", "Ploy", "Nong", "Arm", "Golf", "Pond", "Bow", "Joy", "Ning", "Pim", "Fah", "Tan", "Nut", "Earth", "Film", "Gun", "Pete", "Jay", "Book", "Pang" ]


worldNames : List String
worldNames =
    [ "Hiro_k", "nico59", "ana.lu", "jo_mtl", "elif", "mateo", "dani", "irina", "olek", "tomasz", "kaito", "mei", "jun", "aisha", "omar", "youssef", "fatou", "moussa", "awa", "kofi", "lars", "ingrid", "piet", "bram", "joao", "ines.pt", "chiara", "giulia", "ivan", "olga" ]


initials : List String
initials =
    [ " B.", " M.", " L.", " D.", " R.", " T.", " S.", " K." ]
