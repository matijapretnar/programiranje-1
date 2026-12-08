"""
Reševanje sudokuja s sestopanjem ter z metodo razveji in omeji
================================================================

Sudoku predstavimo kot mrežo 9 x 9, kjer je na vsakem mestu število 1-9 ali
`None` (prazno polje). Vrstice, stolpce in škatle (kvadratke 3 x 3) štejemo od
0 do 8. Škatle so oštevilčene takole:

        0 | 1 | 2
        --+---+--
        3 | 4 | 5
        --+---+--
        6 | 7 | 8

Datoteka je razdeljena na dva dela:

  * POMOŽNE FUNKCIJE (že pripravljene) - branje, izpis, kopiranje, štetje ...
  * NALOGE - metode, ki jih napišete sami.

Na dnu datoteke je blok `if __name__ == "__main__":`, ki sproti preverja,
kako daleč ste prišli. Datoteko poženete z `python3 sudoku.py`.
"""

import time
import traceback

VELIKOST = 9
VELIKOST_SKATLE = 3
STEVILKE = range(1, VELIKOST + 1)

Mesto = tuple[int, int]


class PrevecKorakov(Exception):
    """Sproži se, ko reševanje naredi več korakov, kot je dovoljeno."""


class Sudoku:
    # =========================================================================
    # POMOŽNE FUNKCIJE (že pripravljene)
    # =========================================================================

    def __init__(self, mreza: list[list[int | None]]):
        assert len(mreza) == VELIKOST and all(len(v) == VELIKOST for v in mreza)
        self.mreza = [list(vrstica) for vrstica in mreza]
        # Koliko korakov (rekurzivnih klicev) je naredilo reševanje.
        self.stevec_korakov = 0
        # Največje dovoljeno število korakov (None pomeni brez omejitve).
        self.najvec_korakov: int | None = None

    def korak(self):
        """To pokličite na začetku vsakega rekurzivnega klica reševanja.
        Prešteje korake in reševanje prekine, če jih je preveč."""
        self.stevec_korakov += 1
        if self.najvec_korakov is not None and self.stevec_korakov > self.najvec_korakov:
            raise PrevecKorakov()

    @classmethod
    def iz_niza(cls, niz: str) -> "Sudoku":
        """Sudoku prebere iz niza 81 znakov; prazna polja so '.' ali '0'.
        Presledki in prelomi vrstic se ignorirajo."""
        znaki = [z for z in niz if not z.isspace()]
        assert len(znaki) == VELIKOST * VELIKOST, f"Pričakujem 81 znakov, dobil {len(znaki)}"
        polja = [None if z in ".0" else int(z) for z in znaki]
        return cls([polja[i * VELIKOST:(i + 1) * VELIKOST] for i in range(VELIKOST)])

    def v_niz(self) -> str:
        """Sudoku zapiše v niz 81 znakov (obratno od `iz_niza`)."""
        return "".join("." if s is None else str(s) for v in self.mreza for s in v)

    def kopija(self) -> "Sudoku":
        return Sudoku(self.mreza)

    def __getitem__(self, mesto: Mesto) -> int | None:
        vrstica, stolpec = mesto
        return self.mreza[vrstica][stolpec]

    def __setitem__(self, mesto: Mesto, stevilka: int | None):
        vrstica, stolpec = mesto
        self.mreza[vrstica][stolpec] = stevilka

    def __eq__(self, drugi) -> bool:
        return isinstance(drugi, Sudoku) and self.mreza == drugi.mreza

    def __repr__(self) -> str:
        return f"Sudoku.iz_niza({self.v_niz()!r})"

    def __str__(self) -> str:
        return self.izpis()

    def izpis(self) -> str:
        """Vrne mrežo kot lepo oblikovan niz."""
        crta = "+-------+-------+-------+"
        vrstice = [crta]
        for i, vrstica in enumerate(self.mreza):
            deli = []
            for j, stevilka in enumerate(vrstica):
                if j % VELIKOST_SKATLE == 0:
                    deli.append("|")
                if stevilka is None:
                    deli.append(".")
                else:
                    deli.append(str(stevilka))
            deli.append("|")
            vrstice.append(" ".join(deli))
            if i % VELIKOST_SKATLE == VELIKOST_SKATLE - 1:
                vrstice.append(crta)
        return "\n".join(vrstice)

    def natisni(self):
        print(self.izpis())

    def natisni_kandidate(self, kandidati: dict[Mesto, list[int]] | None = None):
        """Izpiše mrežo, kjer je pri vsakem praznem polju napisano število
        kandidatov (če slovar kandidatov ni podan, ga izračuna)."""
        if kandidati is None:
            kandidati = self.vsi_kandidati()
        crta = "+-------+-------+-------+"
        print(crta)
        for i in range(VELIKOST):
            deli = []
            for j in range(VELIKOST):
                if j % VELIKOST_SKATLE == 0:
                    deli.append("|")
                if self[i, j] is None:
                    deli.append(str(len(kandidati[i, j])))
                else:
                    deli.append("·")
            deli.append("|")
            print(" ".join(deli))
            if i % VELIKOST_SKATLE == VELIKOST_SKATLE - 1:
                print(crta)

    # --- Pomožne funkcije za indekse -----------------------------------------

    @staticmethod
    def stevilka_skatle(vrstica: int, stolpec: int) -> int:
        """Vrne številko škatle (0-8), v kateri leži polje (vrstica, stolpec)."""
        return (vrstica // VELIKOST_SKATLE) * VELIKOST_SKATLE + stolpec // VELIKOST_SKATLE

    @staticmethod
    def polja_v_skatli(skatla: int) -> list[Mesto]:
        """Vrne seznam vseh 9 polj (vrstica, stolpec) v dani škatli."""
        zacetna_vrstica = (skatla // VELIKOST_SKATLE) * VELIKOST_SKATLE
        zacetni_stolpec = (skatla % VELIKOST_SKATLE) * VELIKOST_SKATLE
        return [
            (zacetna_vrstica + i, zacetni_stolpec + j)
            for i in range(VELIKOST_SKATLE)
            for j in range(VELIKOST_SKATLE)
        ]

    def vrstica(self, vrstica: int) -> list[int | None]:
        return list(self.mreza[vrstica])

    def stolpec(self, stolpec: int) -> list[int | None]:
        return [self.mreza[i][stolpec] for i in range(VELIKOST)]

    def skatla(self, skatla: int) -> list[int | None]:
        return [self[mesto] for mesto in self.polja_v_skatli(skatla)]

    def prazna_mesta(self) -> list[Mesto]:
        """Vrne seznam vseh praznih mest (vrstica, stolpec)."""
        return [
            (i, j)
            for i in range(VELIKOST)
            for j in range(VELIKOST)
            if self.mreza[i][j] is None
        ]

    def prvo_prazno_mesto(self) -> Mesto | None:
        """Vrne prvo prazno mesto (po vrsticah) ali None, če je mreža polna."""
        for i in range(VELIKOST):
            for j in range(VELIKOST):
                if self.mreza[i][j] is None:
                    return (i, j)
        return None

    def je_polna(self) -> bool:
        return self.prvo_prazno_mesto() is None

    # =========================================================================
    # NALOGE
    # =========================================================================

    # --- 1. naloga: ali je številka že uporabljena? --------------------------

    def ni_v_vrstici(self, vrstica: int, stevilka: int) -> bool:
        """Vrne True, če se `stevilka` še NE pojavi v dani vrstici."""
        return not stevilka in self.vrstica(vrstica)

    def ni_v_stolpcu(self, stolpec: int, stevilka: int) -> bool:
        """Vrne True, če se `stevilka` še NE pojavi v danem stolpcu."""
        return stevilka not in self.stolpec(stolpec)

    def ni_v_skatli(self, skatla: int, stevilka: int) -> bool:
        """Vrne True, če se `stevilka` še NE pojavi v dani škatli (0-8).
        Namig: `self.polja_v_skatli(skatla)`."""
        return all(self[mesto] != stevilka for mesto in self.polja_v_skatli(skatla))
        
    def lahko_postavim(self, vrstica: int, stolpec: int, stevilka: int) -> bool:
        """Vrne True, če lahko `stevilka` postavimo na (prazno) mesto
        (vrstica, stolpec), ne da bi kršili pravila.
        Namig: `self.stevilka_skatle(vrstica, stolpec)`."""
        skatla = self.stevilka_skatle(vrstica, stolpec)
        return (
            self.ni_v_vrstici(vrstica, stevilka) and
            self.ni_v_stolpcu(stolpec, stevilka) and
            self.ni_v_skatli(skatla, stevilka)
        )

    # --- 2. naloga: kandidati -------------------------------------------------

    def kandidati(self, vrstica: int, stolpec: int) -> list[int]:
        """Vrne urejen seznam vseh številk, ki jih lahko postavimo na
        prazno mesto (vrstica, stolpec)."""
        mozne = []
        for stevilka in STEVILKE:
            if self.lahko_postavim(vrstica, stolpec, stevilka):
                mozne.append(stevilka)
        return mozne
        # return [s for s in STEVILKE if self.lahko_postavim(vrstica, stolpec, s)]

    # --- 3. naloga: ali je sudoku pravilno rešen? -----------------------------

    def je_veljavna_resitev(self) -> bool:
        """Vrne True, če je mreža polna in v vsaki vrstici, stolpcu in škatli
        nastopa vsaka od številk 1-9 natanko enkrat.
        Namig: `self.vrstica(i)`, `self.stolpec(i)`, `self.skatla(i)`."""
        vse_stevilke = set(STEVILKE)
        return all(
            set(self.vrstica(i)) == vse_stevilke
            and set(self.stolpec(i)) == vse_stevilke
            and set(self.skatla(i)) == vse_stevilke
            for i in range(VELIKOST)
        )

    # --- 4. naloga: preprosto sestopanje -------------------------------------

    def resi_sestopanje(self) -> bool:
        """Sudoku reši s sestopanjem (spreminja `self.mreza`).
        Vrne True, če je rešitev našel, sicer False (mreža je takrat
        povrnjena v začetno stanje)."""
        self.korak()  # štetje korakov - pustite to vrstico
        mesto = self.prvo_prazno_mesto()
        
        if mesto is None:
            return True
        
        vrstica, stolpec = mesto
        for stevilka in STEVILKE:
            if self.lahko_postavim(vrstica, stolpec, stevilka):
                self[mesto] = stevilka
                if self.resi_sestopanje():
                    return True
            
            self[mesto] = None
            
        return False

    # --- 5. naloga: vsi kandidati naenkrat ------------------------------------

    def vsi_kandidati(self) -> dict[Mesto, list[int]]:
        """Vrne slovar, ki vsakemu praznemu mestu priredi seznam kandidatov."""
        kandidati = {}
        for mesto in self.prazna_mesta():
            kandidati[mesto] = self.kandidati(mesto[0], mesto[1])
        return kandidati
        # return {mesto: self.kandidati(*mesto) for mesto in self.prazna_mesta()}

    def naslednje_mesto(self, kandidati: dict[Mesto, list[int]]) -> Mesto | None:
        """Vrne prazno mesto z najmanj kandidati (ali None, če ni praznih mest)."""
        if not kandidati:
            return None
        return min(kandidati, key=lambda mesto: len(kandidati[mesto]))

    # --- 6. naloga: razveji in omeji -----------------------------------------

    def resi_razveji_in_omeji(self) -> bool:
        """Sudoku reši s sestopanjem, le da se vedno razveji na mestu z
        najmanj kandidati (uporabite `vsi_kandidati` in `naslednje_mesto`).
        Vrne isto kot `resi_sestopanje` (in mrežo ob neuspehu prav tako
        povrne v začetno stanje).
        Namig: začnite s kopijo `resi_sestopanje` in jo spremenite."""
        self.korak()  # štetje korakov - pustite to vrstico
        kandidati = self.vsi_kandidati()
        mesto = self.naslednje_mesto(kandidati)
        
        if mesto is None:
            return True
        
        for stevilka in kandidati[mesto]:
            self[mesto] = stevilka
            if self.resi_razveji_in_omeji():
                return True
        self[mesto] = None
            
        return False

    # --- 7. naloga: hitrejše iskanje vseh kandidatov --------------------------
    #
    # Primerjajte čase: razveji in omeji naredi veliko manj korakov kot
    # sestopanje, a je vsak korak precej dražji. Koliko primerjav naredi
    # `vsi_kandidati` na en korak? Ali bi šlo hitreje?
    #
    #
    # `vsi_kandidati` za VSAKO prazno mesto in VSAKO številko znova preleti
    # vrstico, stolpec in škatlo: približno 50 mest * 9 številk * 27 polj
    # ≈ 12 000 primerjav na korak. Zato razveji in omeji sicer naredi
    # veliko manj korakov, a je vsak korak precej dražji.
    #
    # Bolje: mrežo preletimo samo ENKRAT in si za vsako vrstico, stolpec in
    # škatlo zapomnimo MNOŽICO že uporabljenih številk (27 množic, 81 polj).
    # Kandidati za mesto so potem razlika množic, kar je zelo hitro.

    def vsi_kandidati_hitro(self) -> dict[Mesto, list[int]]:
        """Isto kot `vsi_kandidati`, vendar hitreje."""
        v_vrstici = [set() for _ in range(VELIKOST)]
        v_stolpcu = [set() for _ in range(VELIKOST)]
        v_skatli = [set() for _ in range(VELIKOST)]
        prazna = []

        for i in range(VELIKOST):
            for j in range(VELIKOST):
                stevilka = self.mreza[i][j]
                if stevilka is None:
                    prazna.append((i, j))
                else:
                    v_vrstici[i].add(stevilka)
                    v_stolpcu[j].add(stevilka)
                    v_skatli[self.stevilka_skatle(i, j)].add(stevilka)

        vse = set(STEVILKE)
        return {
            (i, j): sorted(vse - v_vrstici[i] - v_stolpcu[j] - v_skatli[self.stevilka_skatle(i, j)])
            for (i, j) in prazna
        }

    def resi_razveji_in_omeji_hitro(self) -> bool:
        """Enako kot `resi_razveji_in_omeji`, le da uporablja
        `vsi_kandidati_hitro`. Naredi ENAKO korakov, a je hitrejša."""
        self.korak()  # štetje korakov - pustite to vrstico
        kandidati = self.vsi_kandidati_hitro()
        mesto = self.naslednje_mesto(kandidati)
        
        if mesto is None:
            return True
        
        for stevilka in kandidati[mesto]:
            self[mesto] = stevilka
            if self.resi_razveji_in_omeji_hitro():
                return True
        self[mesto] = None
            
        return False

    # --- 8. naloga (dodatno): število rešitev ---------------------------------

    def stevilo_resitev(self, meja: int = 2) -> int:
        """Vrne število rešitev sudokuja, vendar štetje ustavi, ko jih najde
        `meja` (vrne torej najmanj od števila rešitev in `meja`).
        Ko funkcija konča, mora biti mreža ENAKA kot na začetku.

        Primeri: pravi sudoku -> 1, brez rešitve -> 0, prazna mreža -> meja.
        """
        kandidati = self.vsi_kandidati_hitro()
        mesto = self.naslednje_mesto(kandidati)
        if mesto is None:
            return 1
        skupaj = 0
        for stevilka in kandidati[mesto]:
            self[mesto] = stevilka
            skupaj += self.stevilo_resitev(meja - skupaj)
            if skupaj >= meja:
                break
        # Mesto izpraznimo VEDNO - tudi ko smo rešitev(e) našli. Za razliko
        # od `resi_sestopanje` tu po najdeni rešitvi iščemo naprej, zato
        # mora biti mreža po vsakem klicu taka, kot je bila pred njim.
        self[mesto] = None
        return skupaj


# =============================================================================
# PRIMERI
# =============================================================================

# Primer z Wikipedije - lahek.
LAHEK = """
53..7....
6..195...
.98....6.
8...6...3
4..8.3..1
7...2...6
.6....28.
...419..5
....8..79
"""

# Srednje težek.
SREDNJI = """
..3.2.6..
9..3.5..1
..18.64..
..81.29..
7.......8
..67.82..
..26.95..
8..2.3..9
..5.1.3..
"""

# Arto Inkala (2012) - "najtežji sudoku na svetu" (za ljudi).
TEZEK = """
8........
..36.....
.7..9.2..
.5...7...
....457..
...1...3.
..1....68
..85...1.
.9....4..
"""

# Primer Petra Norviga: preprosto sestopanje po vrsticah porabi milijone
# korakov, razveji in omeji pa le nekaj sto.
NORVIG = """
4.....8.5
.3.......
...7.....
.2.....6.
....8.4..
....1....
...6.3.7.
5..2.....
1.4......
"""

# Ima več rešitev - ni pravi sudoku.
VEC_RESITEV = """
.........
.........
.........
...123...
...456...
...789...
.........
.........
.........
"""

# Lahek sudoku z enim dodanim (napačnim) poljem. Na prvi pogled ni nobene
# kršitve in vsako prazno mesto ima vsaj enega kandidata, rešitve pa ni.
BREZ_RESITVE = """
53..7....
6..195...
.98....6.
8...6...3
4..8.3..1
7...2...6
.6....28.
...419..5
....8.679
"""


# =============================================================================
# POMOŽNE FUNKCIJE ZA TESTIRANJE
# =============================================================================

# Testi reševanja obupajo po toliko korakih (da se ne zataknejo, če je v
# sestopanju napaka).
NAJVEC_KORAKOV_TEST = 1_000_000


def stopaj(sudoku: Sudoku, metoda: str, najvec_korakov: int | None = None):
    """Na KOPIJI sudokuja požene dano metodo (npr. "resi_sestopanje") in
    izpiše čas ter število korakov. Če je podan `najvec_korakov`, se
    reševanje po toliko korakih prekine."""
    kopija = sudoku.kopija()
    kopija.najvec_korakov = najvec_korakov
    zacetek = time.perf_counter()
    try:
        uspeh = getattr(kopija, metoda)()
        stanje = "rešen" if uspeh else "ni rešitve"
        try:
            if uspeh and not kopija.je_veljavna_resitev():
                stanje = "NAPAČNO!"
        except NotImplementedError:
            pass  # 3. naloga še ni rešena, zato rešitve ne moremo preveriti
    except PrevecKorakov:
        stanje = "obupal"
    cas = time.perf_counter() - zacetek
    print(f"  {metoda:<30} {stanje:<10} {kopija.stevec_korakov:>9} korakov  {1000 * cas:>9.1f} ms")


def primerjaj(ime: str, niz: str, metode: list[str], najvec_korakov: int = 200_000):
    print(f"{ime}:")
    sudoku = Sudoku.iz_niza(niz)
    for metoda in metode:
        try:
            stopaj(sudoku, metoda, najvec_korakov)
        except NotImplementedError:
            print(f"  {metoda:<30} (še ni implementirano)")
    print()


def _test(ime: str, pogoj: bool):
    print(f"  [{'OK' if pogoj else 'NAPAKA'}] {ime}")


def _sudoku_za_test(niz: str) -> Sudoku:
    """Sudoku, katerega reševanje obupa po NAJVEC_KORAKOV_TEST korakih."""
    sudoku = Sudoku.iz_niza(niz)
    sudoku.najvec_korakov = NAJVEC_KORAKOV_TEST
    return sudoku


def poskusi(ime: str, funkcija):
    """Požene funkcijo in lepo poroča, če naloga še ni rešena ali če pride
    do napake. Tudi ob napaki se izvajanje nadaljuje z naslednjo nalogo."""
    print(f"=== {ime} ===")
    try:
        funkcija()
    except NotImplementedError:
        print("  (še ni implementirano)")
    except PrevecKorakov:
        print(f"  [NAPAKA] reševanje je naredilo več kot {NAJVEC_KORAKOV_TEST} korakov"
              " - ali se je zaciklalo?")
    except RecursionError:
        print("  [NAPAKA] rekurzija je pregloboka - ali se rekurzivni klic"
              " res pokliče na manjšem problemu (z eno izpolnjeno številko več)?")
    except Exception:
        print("  [NAPAKA] med izvajanjem je prišlo do izjeme:")
        for vrstica in traceback.format_exc().splitlines():
            print("    " + vrstica)
    print()


# =============================================================================
# TESTI
# =============================================================================


def test_ni_v():
    s = Sudoku.iz_niza(LAHEK)
    _test("5 je v vrstici 0", not s.ni_v_vrstici(0, 5))
    _test("1 ni v vrstici 0", s.ni_v_vrstici(0, 1))
    _test("8 je v stolpcu 0", not s.ni_v_stolpcu(0, 8))
    _test("1 ni v stolpcu 0", s.ni_v_stolpcu(0, 1))
    _test("9 je v škatli 0", not s.ni_v_skatli(0, 9))
    _test("1 ni v škatli 0", s.ni_v_skatli(0, 1))
    _test("5 je v škatli 8", not s.ni_v_skatli(8, 5))
    _test("1 ni v škatli 8", s.ni_v_skatli(8, 1))
    _test("9 je v škatli 7, ne pa v škatli 6",
          not s.ni_v_skatli(7, 9) and s.ni_v_skatli(6, 9))
    _test("lahko_postavim(0, 2, 1)", s.lahko_postavim(0, 2, 1))
    _test("ne lahko_postavim(0, 2, 6) (6 je v škatli)", not s.lahko_postavim(0, 2, 6))


def test_kandidati():
    s = Sudoku.iz_niza(LAHEK)
    _test("kandidati(0, 2) == [1, 2, 4]", s.kandidati(0, 2) == [1, 2, 4])
    _test("kandidati(4, 4) == [5]", s.kandidati(4, 4) == [5])
    _test("kandidati(6, 0) == [1, 3, 9]", s.kandidati(6, 0) == [1, 3, 9])


def test_veljavnost():
    resen = Sudoku.iz_niza(
        "534678912672195348198342567859761423426853791713924856961537284287419635345286179"
    )
    _test("rešen sudoku je veljaven", resen.je_veljavna_resitev())
    _test("nerešen sudoku ni veljaven", not Sudoku.iz_niza(LAHEK).je_veljavna_resitev())
    # Zamenjamo dve števili v vrstici - vrstice so OK, stolpci pa ne.
    pokvarjen = resen.kopija()
    pokvarjen[0, 0], pokvarjen[0, 1] = pokvarjen[0, 1], pokvarjen[0, 0]
    _test("zamenjani števili v vrstici", not pokvarjen.je_veljavna_resitev())
    # Zamaknjena mreža: vrstice in stolpci so pravilni, škatle pa ne.
    zamaknjen = Sudoku([[(i + j) % 9 + 1 for j in range(9)] for i in range(9)])
    _test("vrstice in stolpci OK, škatle ne", not zamaknjen.je_veljavna_resitev())


def test_sestopanje():
    for ime, niz in [("lahek", LAHEK), ("srednji", SREDNJI), ("težek", TEZEK)]:
        s = _sudoku_za_test(niz)
        _test(f"{ime} je rešen", s.resi_sestopanje() and s.je_veljavna_resitev())
    s = _sudoku_za_test(BREZ_RESITVE)
    _test("brez rešitve vrne False", not s.resi_sestopanje())
    _test("brez rešitve pusti mrežo nespremenjeno", s == Sudoku.iz_niza(BREZ_RESITVE))


def test_vsi_kandidati():
    s = Sudoku.iz_niza(LAHEK)
    vsi = s.vsi_kandidati()
    _test("vsi_kandidati ima 51 praznih mest", len(vsi) == 51)
    _test("vsi_kandidati[(0, 2)] == [1, 2, 4]", vsi[(0, 2)] == [1, 2, 4])
    mesto = s.naslednje_mesto(vsi)
    _test("naslednje mesto ima 1 kandidata", len(vsi[mesto]) == 1)
    _test("naslednje_mesto({}) je None", s.naslednje_mesto({}) is None)
    print("  Število kandidatov za vsako prazno polje (sudoku TEZEK):")
    Sudoku.iz_niza(TEZEK).natisni_kandidate()


def test_razveji_in_omeji():
    # Težkega tu ne rešujemo, ker je s počasnim `vsi_kandidati` predolg.
    for ime, niz in [("lahek", LAHEK), ("srednji", SREDNJI), ("Norvig", NORVIG)]:
        s = _sudoku_za_test(niz)
        _test(f"{ime} je rešen", s.resi_razveji_in_omeji() and s.je_veljavna_resitev())
    s = _sudoku_za_test(BREZ_RESITVE)
    _test("brez rešitve vrne False", not s.resi_razveji_in_omeji())
    _test("brez rešitve pusti mrežo nespremenjeno", s == Sudoku.iz_niza(BREZ_RESITVE))


def test_hitro():
    for ime, niz in [("lahek", LAHEK), ("težek", TEZEK), ("brez rešitve", BREZ_RESITVE)]:
        s = Sudoku.iz_niza(niz)
        _test(f"{ime}: vsi_kandidati_hitro == vsi_kandidati",
              s.vsi_kandidati_hitro() == s.vsi_kandidati())
    for ime, niz in [("težek", TEZEK), ("Norvig", NORVIG)]:
        s = _sudoku_za_test(niz)
        _test(f"{ime} je rešen", s.resi_razveji_in_omeji_hitro() and s.je_veljavna_resitev())


def test_stevilo_resitev():
    for ime, niz, pricakovano in [("težek", TEZEK, 1), ("brez rešitve", BREZ_RESITVE, 0),
                                  ("več rešitev", VEC_RESITEV, 2)]:
        s = Sudoku.iz_niza(niz)
        _test(f"{ime} ima {pricakovano} rešitev (z mejo 2)", s.stevilo_resitev() == pricakovano)
        _test(f"{ime}: mreža ostane nespremenjena", s == Sudoku.iz_niza(niz))
    _test("več rešitev z mejo 5 vrne 5", Sudoku.iz_niza(VEC_RESITEV).stevilo_resitev(5) == 5)


def primerjava():
    metode = ["resi_sestopanje", "resi_razveji_in_omeji", "resi_razveji_in_omeji_hitro"]
    for ime, niz in [("Lahek", LAHEK), ("Srednji", SREDNJI), ("Težek", TEZEK),
                     ("Norvig", NORVIG), ("Brez rešitve", BREZ_RESITVE)]:
        primerjaj(ime, niz, metode)


if __name__ == "__main__":
    sudoku = Sudoku.iz_niza(TEZEK)
    print("Začetni sudoku:")
    sudoku.natisni()
    print()

    # Testi, označeni s POČASI, trajajo nekaj sekund. Ko delate na drugih
    # nalogah, jih lahko zakomentirate (pred vrstico dodajte #), da vam
    # ni treba vsakič čakati.
    poskusi("1. ni_v_vrstici / ni_v_stolpcu / ni_v_skatli", test_ni_v)
    poskusi("2. kandidati", test_kandidati)
    poskusi("3. je_veljavna_resitev", test_veljavnost)
    poskusi("4. resi_sestopanje", test_sestopanje)
    poskusi("5. vsi_kandidati / naslednje_mesto", test_vsi_kandidati)
    poskusi("6. resi_razveji_in_omeji", test_razveji_in_omeji)
    poskusi("7. vsi_kandidati_hitro", test_hitro)
    poskusi("8. stevilo_resitev (dodatno)", test_stevilo_resitev)
    poskusi("Primerjava hitrosti (obupamo po 200 000 korakih)", primerjava)  # POČASI

    def koncni_izpis():
        if sudoku.resi_razveji_in_omeji_hitro():
            print("Rešitev:")
            sudoku.natisni()

    poskusi("Rešitev", koncni_izpis)
