import {describe,it,expect} from 'vitest';
const {lineDiff}=await import(new URL('../src/serve/ui/diff.js',import.meta.url).href);
describe('bounded workflow source diff',()=>{
 for(const [before,after] of [['a\nb\nc','a\nB\nc'],['','new'],['old',''],['x\nx\ny','x\ny\nx'],['same','same'],['<script>alert(1)</script>','<img src=x onerror=alert(1)>'],[Array(700).fill('old').join('\n'),Array(700).fill('new').join('\n')]]){
  it(`reconstructs both sides (${before.length},${after.length})`,()=>{
   const rows=lineDiff(before,after);expect(rows.filter((r:any)=>r.kind!=='add').map((r:any)=>r.text).join('\n')).toBe(before);expect(rows.filter((r:any)=>r.kind!=='remove').map((r:any)=>r.text).join('\n')).toBe(after);
  });
 }
 it('identifies separate small changes without losing unchanged middle context',()=>{expect(lineDiff('a\nb\nc\nd\ne','a\nB\nc\nD\ne')).toEqual([{kind:'context',text:'a'},{kind:'remove',text:'b'},{kind:'add',text:'B'},{kind:'context',text:'c'},{kind:'remove',text:'d'},{kind:'add',text:'D'},{kind:'context',text:'e'}]);});
});
