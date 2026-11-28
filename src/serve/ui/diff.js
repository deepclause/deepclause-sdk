// Bounded, dependency-free line diff. No HTML from source is ever interpreted.
export function lineDiff(before,after){
  const a=String(before).split('\n',16001),b=String(after).split('\n',16001),result=[];
  let start=0,endA=a.length,endB=b.length;
  while(start<endA && start<endB && a[start]===b[start]){result.push({kind:'context',text:a[start]});start++;}
  while(endA>start && endB>start && a[endA-1]===b[endB-1]){endA--;endB--;}
  const n=endA-start,m=endB-start;
  if(n*m<=250000){
    const width=m+1,dp=new Uint16Array((n+1)*width);
    for(let i=n-1;i>=0;i--)for(let j=m-1;j>=0;j--)dp[i*width+j]=a[start+i]===b[start+j] ? dp[(i+1)*width+j+1]+1 : Math.max(dp[(i+1)*width+j],dp[i*width+j+1]);
    let i=0,j=0;while(i<n || j<m){if(i<n && j<m && a[start+i]===b[start+j]){result.push({kind:'context',text:a[start+i]});i++;j++;}else if(i<n && (j===m || dp[(i+1)*width+j]>=dp[i*width+j+1]))result.push({kind:'remove',text:a[start+i++]});else result.push({kind:'add',text:b[start+j++]});}
  }else{for(let i=start;i<endA;i++)result.push({kind:'remove',text:a[i]});for(let j=start;j<endB;j++)result.push({kind:'add',text:b[j]});}
  for(let i=endA;i<a.length;i++)result.push({kind:'context',text:a[i]});
  if(a.length>16000 || b.length>16000)result.push({kind:'context',text:'… Diff limited to the first 16,000 lines.'});
  return result;
}
