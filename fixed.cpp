/********************************************************************/
/* NAME: MOISES GONZALEZ */
/* ASGT: Activity 1 */
/* ORGN: CSUB - CMPS 3500 */
/* FILE: fixed.cpp */
/* DATE: 09/07/2025 */
/********************************************************************/

#include <iostream> 
#include <string> 
#include <bits/stdc++.h>

using namespace std;

int linearSearch(int a[], int n, int x) 
{
    for (int i = 0; i < n; i++) // search one by one
    if (a[i] == x) return i; // return when found
    
    return -1; // if not found
}

int binarySearch(int a[], int beg, int end, int key) // binary search
{
    int mid;  
    if(end >= beg) 
    { 
    mid = (beg + end)/2;    //find midpoint  

    if(a[mid] == key)       //check if match
        return mid+1;
    else if(a[mid] < key) 
        return binarySearch(a,mid+1,end,key); //search right
    else 
        return binarySearch(a,beg,mid-1,key); //search left 
    }  
return -1;

} 

int stepSearch(int a[], int n, int x) // step search
{
    int step = sqrt(n); //amount to step
    int prev = 0;       //track previous location

    while (a[min(step, n)-1] < x) 
    {
    prev = step; step += sqrt(n);
    if (prev >= n) return -1;

    }

    while (a[prev] < x) // linear search begins
    {
    prev++;

    if (prev == min(step, n)) 
        return -1;
    }

    if (a[prev] == x) 
        return prev; 
        return -1; //not found
}

int main () 
{  
    //sorted array
    int a[100] = { 2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47,
        53, 59, 61, 67, 71, 73, 79, 83, 89, 97, 101, 103, 107, 109, 113, 
        127, 131, 137, 139, 149, 151, 157, 163, 167, 173, 179, 181, 191, 
        193, 197, 199, 211, 223, 227, 229, 233, 239, 241, 251, 257, 263, 
        269, 271, 277, 281, 283, 293, 307, 311, 313, 317, 331, 337, 347, 
        349, 353, 359, 367, 373, 379, 383, 389, 397, 401, 409, 419, 421, 
        431, 433, 439, 443, 449, 457, 461, 463, 467, 479, 487, 491, 499, 
        503, 509, 521, 523, 541}; 

    int key; //target to search for
    
    // all set to base result
    int linear_result = -1; 
    int binary_result = -1; 
    int step_result = -1;

    cout<<"Enter the number that is to be searched: "; cin >> key;
    
    //run all searches
    linear_result = linearSearch(a,100, key); 
    binary_result = binarySearch(a, 0, 100, key); 
    step_result = stepSearch(a, 100,key);

    //check if any search found the key
    if((linear_result + binary_result + step_result) != -3)  
    {  
    cout<<"Key found at location using <your answer>: "<< linear_result + 1<<"\n"; 
    cout<<"Key found at location using <your answer>: "<< binary_result <<"\n"; 
    cout<<"Key found at location using <your answer>: "<< step_result + 1 <<"\n\n"; 
    }  
    else {cout<<"Requested key not found\n\n";}
    
}
