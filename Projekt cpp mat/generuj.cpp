#include "generator.h"

int main(int argc, char* argv[])
{
    if(argc != 2) { cout << "Zla ilosc danych wejsciowych!\n"; }
    ifstream dane(argv[1]);
    vector<Klasa> klasy = wczytaj_klasy(dane);
    stworz_klasy(klasy);
    return 0;
}