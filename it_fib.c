#include <stdio.h>
#include <stdlib.h>

void fib_seq(unsigned long long n, unsigned long long *ptr_arr)
{
	
	if (n >= 1) ptr_arr[0] = 0;
	if (n >= 2) ptr_arr[1] = 1;

	for (int i = 2; i < n; i++)
	{
		ptr_arr[i] = ptr_arr[i-1] + ptr_arr[i - 2];
	}
}

void main()
{
	int n = 200;
	unsigned long long arr[200];
	unsigned long long *ptr_arr = arr; //array name acts as pointer
	fib_seq(n,ptr_arr);
	for(int i=0;i<n;i++)
	{
		printf("%d ",arr[i]);
	}
}
