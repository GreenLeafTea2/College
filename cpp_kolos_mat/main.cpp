#include "mtx.h"

int main()
{
    int a,b;
    mtx M;
    cin >> M >> a >> b;

    for(int i=a; i<=b ; i++)
    {
       for(int j=a; j<=b;j++)
       {
          for(int k=a; k<=b; k++)
          {
            mtx X(i, j, k);
            cout << "MACIERZ X" << endl << X << endl << endl;
            cout << "MACIERZ MX^-2" << endl << M*( (X*X).odwrotnosc() ) << endl << endl;
          }
       }
    }


    /*
    mtx I;
    mtx A(5);
    mtx B(2,3,4);
    mtx D(1,1,0);
    */

    //cout << mtx(2,-3,6) << endl << endl << A << endl; 

    /*
    cin >> A >> B;
    cout << A << endl << endl << B;
    return 0; 
    */

    /*
    cout << mtx(1,1,0) * mtx(0,1,1) << endl << endl;
    cout << mtx(0,1,1) * mtx(1,1,0) << endl << endl;
    */

    /*
    cout << D << endl << endl;
    cout << D.odwrotnosc() << endl << endl;
    cout << D << endl << endl;
    */

    /*
    cout << D << endl << endl;
    odwroc(D);
    cout << D << endl << endl;
    */
   return 0;
}