<h1 align="center">
<img src="https://raw.githubusercontent.com/dogecoin/dogecoin/master/share/pixmaps/dogecoin256.svg" alt="Dogecoin" width="256"/>
<br/><br/>
Dogecoin Core [DOGE, Ð]  
</h1>

**WAŻNE: Od sierpnia 2024 r. gałąź `master` jest główną gałęzią integracyjną
i nie jest już stabilna. Przed kompilacją plików binarnych do użytku
produkcyjnego przełącz się na wersję oznaczoną tagiem.**

Dokumentację w innych językach znajdziesz w spisie [doc/intl](../README.md).

Dogecoin to rozwijana przez społeczność kryptowaluta, zainspirowana memem z psem rasy shiba inu. Oprogramowanie Dogecoin Core pozwala każdemu uruchomić węzeł w sieciach blockchain Dogecoina i wykorzystuje funkcję skrótu Scrypt jako dowód pracy (Proof of Work). Powstało na bazie Bitcoin Core i innych kryptowalut.

Informacje o domyślnych opłatach w sieci Dogecoin znajdziesz
w [zaleceniach dotyczących opłat](../../fee-recommendation.md).

## Użytkowanie 💻

Aby rozpocząć przygodę z Dogecoin Core, zapoznaj się z [instrukcją instalacji](../../../INSTALL.md) i samouczkiem [pierwsze kroki](../../getting-started.md).

API JSON-RPC udostępniane przez Dogecoin Core zawiera własną dokumentację, którą można przeglądać poleceniem `dogecoin-cli help`. Szczegółowe informacje o każdym poleceniu wyświetla `dogecoin-cli help <command>`.

### Bardzo porty

Dogecoin Core domyślnie używa portu `22556` do komunikacji peer-to-peer,
która jest potrzebna do synchronizacji łańcucha bloków sieci „mainnet” oraz do
otrzymywania informacji o nowych transakcjach i blokach. Dodatkowo można
otworzyć port JSON-RPC, którym dla węzłów sieci mainnet jest domyślnie `22555`.
Zdecydowanie zaleca się, aby nie udostępniać portów RPC w publicznym internecie.

| Funkcja | mainnet | testnet | regtest |
| :------ | ------: | ------: | ------: |
| P2P     |   22556 |   44556 |   18444 |
| RPC     |   22555 |   44555 |   18332 |

## Trwające prace - plan lotu na Księżyc 🌒

Dogecoin Core to oprogramowanie open source rozwijane przez społeczność. Proces
rozwoju jest otwarty i publicznie widoczny; każdy może zobaczyć kod, dyskutować
o nim i nad nim pracować.

Główne zasoby dla deweloperów:

* [GitHub Projects](https://github.com/dogecoin/dogecoin/projects) służy do
  śledzenia planowanych i trwających prac nad nadchodzącymi wydaniami.
* [GitHub Discussions](https://github.com/dogecoin/dogecoin/discussions) służy
  do omawiania planowanych i nieplanowanych funkcji, związanych zarówno
  z rozwojem oprogramowania Dogecoin Core, jak i z protokołami, na których się
  opiera, oraz z samym DOGE.

### Strategia wersjonowania
Numery wersji mają postać ```major.minor.patch```.

### Gałęzie
W tym repozytorium istnieją 4 rodzaje gałęzi:

- **master:** Niestabilna, zawiera najnowszy kod będący w trakcie rozwoju.
- **maintenance (utrzymaniowa):** Stabilna, zawiera najnowszą wersję
  poprzednich wydań, które są nadal aktywnie utrzymywane.
  Format: ```<version>-maint```
- **development (rozwojowa):** Niestabilna, zawiera nowy kod dla nadchodzących
  wydań. Format: ```<version>-dev```
- **archive (archiwalna):** Stabilne, niezmienne gałęzie starych wersji, które
  nie są już modyfikowane, ponieważ nie są już utrzymywane.

***Pull requesty zgłaszaj do gałęzi `master`***

*Gałęzie utrzymaniowe są zmieniane wyłącznie w ramach wydań. Gdy planowane jest*
*wydanie, tworzona jest gałąź rozwojowa, do której opiekunowie projektu*
*przenoszą wybrane commity z gałęzi master (cherry-pick).*

## Współtworzenie 🤝

Jeśli znajdziesz błąd lub napotkasz problemy z tym oprogramowaniem, zgłoś to
w [systemie zgłoszeń](https://github.com/dogecoin/dogecoin/issues/new?assignees=&labels=bug&template=bug_report.md&title=%5Bbug%5D+).

Aby dowiedzieć się, jak wziąć udział w rozwoju Dogecoin Core, przeczytaj
[przewodnik dla współtwórców](../../../CONTRIBUTING.md). Często pojawiają się
[tematy, w których potrzebna jest pomoc](https://github.com/dogecoin/dogecoin/labels/help%20wanted).
Twój wkład będzie tam miał duże znaczenie i spotka się z bardzo docenieniem. wow.

## Bardzo często zadawane pytania ❓

Masz pytanie dotyczące Dogecoina? Być może odpowiedź znajduje się już
w [FAQ](../../FAQ.md) lub w dziale
[pytań i odpowiedzi](https://github.com/dogecoin/dogecoin/discussions/categories/q-a)
na forum dyskusyjnym!

## Licencja - dużo licencja ⚖️
Dogecoin Core jest udostępniany na warunkach licencji MIT. Więcej informacji
znajdziesz w pliku [COPYING](../../../COPYING).
