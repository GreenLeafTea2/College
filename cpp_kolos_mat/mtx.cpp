#include "mtx.h"

mtx::mtx() { x = 0; y = 0; z = 0; }
mtx::mtx(int lambda) { x = lambda; z = lambda; y = 0; }
mtx::mtx(int a, int b, int c) { x = a; y = b; z = c; }

ostream& operator<<(ostream& out, mtx m)
{
    if(m.x >= 0 && m.y >= 0 ) { out << "1  " << m.x << "  " << m.y << endl; }
    else if(m.x >= 0 && m.y < 0) { out << "1  " << m.x << " " << m.y << endl; }
    else if(m.x < 0 && m.y >= 0) { out << "1 " << m.x << "  " << m.y << endl; }
    else { out << "1 " << m.x << " " << m.y << endl; }

    if(m.z >= 0) { out << "0  1  " << m.z << endl; }
    else { out << "0  1 " << m.z << endl; }
    out << "0  0  1";
    return out;
}

istream& operator>>(istream& in, mtx& m)
{
    in >> m.x >> m.y >> m.z;
    return in;
}

mtx mtx::operator*(mtx B)
{
    int c1 = x + B.x;
    int c2 = y + B.y + x*(B.z);
    int c3 = z + B.z;
    return mtx(c1, c2, c3);
}

void odwroc(mtx& C)
{
    int a = -C.x;
    int b = C.x*C.z - C.y; 
    int c = -C.z;

    C.x = a;
    C.y = b;
    C.z = c;
}

mtx mtx::odwrotnosc()
{
    int a = -x;
    int b = x*z - y; 
    int c = -z;
    return mtx(a,b,c);
}