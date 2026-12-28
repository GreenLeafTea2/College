#include <iostream>

using namespace std;

class mtx
{
private:
    int x;
    int y;
    int z;

public:
    mtx();
    mtx(int lambda);
    mtx(int a, int b, int c);
    int getx() { return x; }
    int gety() { return y; }
    int getz() { return z; }

    friend ostream& operator<<(ostream& out, mtx m);
    friend istream& operator>>(istream& in, mtx& m);
    mtx operator*(mtx B);

    friend void odwroc(mtx& C);
    mtx odwrotnosc();

};