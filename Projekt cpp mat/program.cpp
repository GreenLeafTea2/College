#include "nowe_klasy.h"
//g++ generuj.cpp generator.cpp - generuje plik tworzacy klasy
//plik tworzacy klasy przyjmuje argument - plik .txt z danymi
//g++ program.cpp nowe_klasy.cpp - glowny program uzywajacy nowych klas

template <typename T>
void zapisz_do(ofstream& out, T a)
{
    out << a;
}
template <typename T>
void czytaj(T a)
{
    cout << a;
}
template <typename T>
void wczytaj_z(ifstream& in, T a)
{
    in >> a;
}

int main()
{
    ofstream out("test.txt");
    ksiazka k;
    cin >> k;
    czytaj(k);
    zapisz_do(out, k);
    return 0;
}