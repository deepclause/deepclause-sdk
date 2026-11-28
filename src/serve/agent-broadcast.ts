export interface ReceivingAgent {id:string;name:string;status:string;}
export interface BroadcastReceipt {status:string;agent:string;message:unknown;}
export interface BroadcastResult {agent:string;name:string;status:string;message?:unknown;reason?:string;}

/** Snapshot order is stable. Each send must recheck host permissions at acceptance.
 * There are no retries, implicit recipients or new grants. Acknowledged work is
 * never relabelled as cancelled, even if cancellation races the acknowledgement.
 */
export async function broadcastToRecipients(
  recipients:readonly ReceivingAgent[],
  send:(recipient:ReceivingAgent)=>Promise<BroadcastReceipt>,
  current:()=>boolean,
  signal?:AbortSignal,
){
  const results:BroadcastResult[]=new Array(recipients.length);let next=0;
  const cancelled=()=>signal?.aborted || !current();
  await Promise.all(Array.from({length:Math.min(2,recipients.length)},async()=>{
    while(next<recipients.length){
      const index=next++,recipient=recipients[index];
      if(cancelled()){results[index]={agent:recipient.id,name:recipient.name,status:'skipped',reason:'cancelled'};continue;}
      try{const receipt=await send(recipient);results[index]={...receipt,name:recipient.name};}
      catch(error){const skip=cancelled();results[index]={agent:recipient.id,name:recipient.name,status:skip?'skipped':'failed',reason:skip?'cancelled':error instanceof Error ? error.message : String(error)};}
    }
  }));
  return {status:'completed',accepted:results.filter(item=>item.status==='accepted').length,failed:results.filter(item=>item.status==='failed').length,skipped:results.filter(item=>item.status==='skipped').length,results};
}
