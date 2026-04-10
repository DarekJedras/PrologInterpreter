Projekt zawiera implementację Prologa.
Aby uruchomić aplikację należy użyć polecenia:

    dune exec Prolog [FILE]

gdzie FILE (opcjonalnie) jest nazwą pliku zawierającego bazę danych.

W pliku z bazą danych nie należy umieszczać zapytań - wyłącznie fakty i reguły.

Po uruchomieniu aplikacja wczytuje fakty i reguły z pliku, a następnie przechodzi w tryb interaktywny.
W trybie interaktywnym można dodawać kolene fakty i reguły (aktywne wyłącznie w danej sesji)
oraz zadawać zapytania rozpoczęte symbolem "?-".

Do wyłączenia aplikacji służy polecenie ":q".

Aplikacja umożliwia używanie operatorów:
- is (prefiksowo oraz infiksowo) pod warunkiem, że drugi argument obliczy się do liczby;
- <, > (wyłącznie infiksowo) pod warunkiem, że oba argumenty obliczą się do liczby;
- +, -, *, / (wyłącznie infiksowo) pod warunkiem, że oba argumenty są liczbami albo zmiennymi, które obliczą się do liczby.
