/* Generates a BCKW file out of "input_map.txt" which, when interpreted (by bckw_interpreter.hs),
 *      reads its input (from main.in) and replaces symbols by their meaning (by writing to main.out),
 *      as described in "input_map.txt" (one line = one mapping, the first char being the input)
 */

#include <iostream>
#include <string>
using namespace std;

int main()
{
    string buf = "```B`W`WK``CB`W`WK\n`G\n`W``C``C`E\\\\````P\\\\GP`C``BK`WK\n";

    char c;
    while(cin.get(c))
    {
        string tmp(1, c);
        buf += "`W``C``C`E\\" + tmp;
        string buf2 = "";
        string buf3 = "`WK";
        cin.get(c);
        while(c != '\n' and not cin.eof())
        {
            string tmp2(1, c);
            buf2 = "``" + buf2 + "P\\" + tmp2;
            // buf3 = "``C" + buf3 + "\\" + tmp2;
            cin.get(c);
        }
        buf += buf2 + "`C``BK" + buf3 + '\n';
    }
    cout << buf << "``CP``CKn";
    return 0;
}