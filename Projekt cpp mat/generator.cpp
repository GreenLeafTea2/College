#include "generator.h"

vector<Klasa> wczytaj_klasy(ifstream& in)
{
    vector<Klasa> klasy;
    string line;
    int i=-1;

    while(getline(in, line))
    {
        stringstream ss(line);
        string word; 
        ss >> word;

        if(word == "klasa")
        {
            ss >> word;
            klasy.push_back( {word, {}} );
            i++;
        }
        else if(word == "pole")
        {
            string typ, nazwa;
            if( !(ss >> typ) ) { cout << "Niepoprawne dane! Brak typu pola\n"; break; }
            if( !(ss >> nazwa) ) { cout << "Niepoprawne dane! Brak nazwy pola\n"; break; }
            (klasy[i].pola).push_back( {typ, nazwa} );
        }
        else if(line.empty()) { continue; }
        else { cout << "Niepoprawne dane!\n"; break; }

    }

    return klasy;
} 

void stworz_klase(Klasa klasa, ofstream& code, ofstream& header)
{
    header << "class " << klasa.nazwa << " {\npublic:\n";
    
    for(int i=0; i < (klasa.pola).size(); i++ )
    {
        header << "   " << (klasa.pola[i]).typ << " " << (klasa.pola[i]).nazwa << ";\n";
    }
    header << "   friend ostream& operator<<(ostream& out," << klasa.nazwa << "& a);\n";
    header << "   friend istream& operator>>(istream& in," << klasa.nazwa << "& a);\n";
    header << "};\n\n";

    code <<"ostream& operator<<(ostream& out," << klasa.nazwa << "& a) {\n";
    code << "   out << " << "\"" << klasa.nazwa << "\"" << " << endl;" << endl;
    for(int i=0; i<klasa.pola.size(); i++)
    {
        code << "   out << " << "\"" << klasa.pola[i].nazwa << " \"" << "<< a." << klasa.pola[i].nazwa << " << endl;" << endl;
    }
    
    code << "return out;\n}" << endl;
    code <<"istream& operator>>(istream& in," << klasa.nazwa << "& a) {\n";
    for(int i=0; i<klasa.pola.size(); i++)
    {
        code << "   in >> " << "a." << klasa.pola[i].nazwa << ";\n";
    }
    code << "return in;\n}" << endl;
}

void stworz_klasy(vector<Klasa> klasy)
{
    ofstream code("nowe_klasy.cpp"), header("nowe_klasy.h");
    header << "#include \"generator.h\" \n\n";
    code <<"#include \"nowe_klasy.h\"\n\n";
    for(int i=0; i<klasy.size(); i++) { stworz_klase(klasy[i], code, header); }
}
