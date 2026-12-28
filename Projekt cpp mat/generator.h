#pragma once

#include <iostream>
#include <fstream>
#include <vector>
#include <sstream>
#include <string>

using namespace std;

struct Pole {
    string typ;
    string nazwa;
};

struct Klasa {
    string nazwa;
    vector<Pole> pola;
};

vector<Klasa> wczytaj_klasy(ifstream& in); 
void stworz_klase(Klasa klasa, ofstream& code, ofstream& header);
void stworz_klasy(vector<Klasa> klasy);

template <typename T>
ostream& operator<<(ostream& out,vector<T>& wektor)
{
    out << endl;
    for(int i=0; i<wektor.size(); i++)
    {
        out << wektor[i];
    }
    return out;
}
template <typename T>
istream& operator>>(istream& in,vector<T>& wektor)
{
    int n;
    cout << "Ile pol ma miec wektor?\n";
    in >> n;
    for(int i=0; i<n;i++) 
    {
        T a;
        in >> a;
        wektor.push_back(a);
    }
    return in;
}
