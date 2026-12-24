# Porównanie stylów ilustracji

Z katalogu głównego uruchom `Rscript makiety/wzornik/build.R`, aby odświeżyć wzornik referencyjny, a następnie `python3 makiety/style/build.py`. Otwórz `dist/style.html` w przeglądarce. Galeria działa offline. Sąsiedni plik `dist/wzornik.html` jest potrzebny tylko do przejścia do pełnego wzornika.

Wybór tematu pokazuje siedem stylów. Skróty „F + G” i „B + E + F + G” ograniczają porównanie do wybranych wariantów. Litery A–G pokazują wszystkie tematy w jednym stylu. Kliknięcie kadru otwiera widok, w którym można zmienić styl strzałkami w poziomie i temat strzałkami w pionie. Przycisk kopiowania linku zapisuje ustawienia galerii poza powiększeniem.

A korzysta z istniejących rysunków kursów, z kadrowaniem i układem dostosowanymi do proporcji 5:2. B wykorzystuje plakaty z `posters.js`, C ilustracje z `editorial.js`, D kadry komiksowe z `draw.js`, a E plansze z `arcade.js`. W E rysunki pikselowe i geometria scen są składane na siatce 400 × 160. Tekst pozostaje wektorowy. Biblioteki B, E, F i G w `shared/illustrations/` są używane także w wykładach. Sekcja „Otwórz wykład w wybranym stylu” zawiera odnośniki do lokalnie zbudowanych stron w `dist/`. Po przebudowie kursów uruchom ponownie generator galerii.

Wariant F z `isometric.js` stosuje rzut izometryczny 2:1, a wariant G z `jrpg.js` pokazuje mapy i osobne portrety dialogowe na siatce 320 × 128.

Po zbudowaniu 22 wykładów uruchom także `python3 makiety/style/frames.py`. W `dist/kadry.html` porównasz kadry i winiety z wykładów. Strzałki ← i → zmieniają kadr. Identyfikator po # pozwala przesłać link do wybranej sceny.
