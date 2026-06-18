/* Generates a BCKW file out of "input_map.txt" which, when interpreted (by bckw_interpreter.hs),
 *      reads its input (from main.in) and replaces symbols by their meaning (by writing to main.out),
 *      as described in "input_map.txt" (one line = one mapping, the first char being the input)
 */

#include <iostream>
#include <string>
using namespace std;

int main()
{
    string buf = "`I\n";
    char c = '8';
    while(cin.get(c))
    {
        string tmp(1, c);
        buf += "`W``C``C`E" + tmp;
        string buf2 = "";
        cin.get(c);
        while(c != '\n' and not cin.eof())
        {
            const string ref = "BCKWIOE`";
            string tmp2(1, c);
            buf2 = "``" + buf2 + (ref.find(c) != string::npos ? "O\\" : "O") + tmp2;
            cin.get(c);
        }
        buf += buf2 + "y\n";
    }
    cout << buf << "n";
    return 0;
}