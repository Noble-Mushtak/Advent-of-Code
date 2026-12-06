import sys

arr={}
for line in sys.stdin:
    if line.strip()=="": continue
    x=int(line.strip())
    if x not in arr: arr[x]=1
    else: arr[x]+=1

arr2=[(v,k) for k,v in arr.items()]
arr2.sort()
print(arr2[-3][1]*arr2[-2][1]*arr2[-1][1])
print(arr2[0][1]*arr2[1][1]*arr2[2][1])
    
