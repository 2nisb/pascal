ask a;
ask b;
int c = 0;
while b {
    c = a%b;
    a = b;
    b = c;
};
print(a);