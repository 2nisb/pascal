
### CHANGE VARIABLES HERE

int n = 200;
# dynamic list allocation not implemented yet
# we need to create a list of size n+1 because it is 0-indiced
list(201) liste;

### 

int i = 0;
while (i<n+1) {
    liste[i] = True;
    i = i+1;
};
liste[0] = 0;
liste[1] = 0;

i = 2;
while (i<n+1) {
    if (liste[i]) then {
        int j = i*i;
        while (j<n+1) {
            liste[j] = False;
            j = j+i;
        };
    } else {;};
    i = i+1;
};

i = 1;
while (i<n+1) {
    if (liste[i]) then {
        print(i);
    } else {;};
    i = i+1;
};
