import { streamText, jsonSchema, type ModelMessage } from 'ai';
import { createModelProvider } from '../prolog/bridge.js';
import type { LLMBackend, LLMBackendResponse, LLMBackendMessage } from '../types.js';

function messagesOf(messages: LLMBackendMessage[]): ModelMessage[] {
  return messages.map(message => {
    if (message.role === 'tool') return { role: 'tool', content: [{ type: 'tool-result', toolCallId: message.toolCallId!, toolName: message.toolName!, output: { type: 'text', value: message.content } }] };
    if (message.role === 'assistant') return { role: 'assistant', content: [
      ...(message.content ? [{ type: 'text' as const, text: message.content }] : []),
      ...(message.toolCalls ?? []).map(call => ({ type: 'tool-call' as const, toolCallId: call.id, toolName: call.name, input: call.arguments })),
    ] };
    if (message.role === 'user' && message.media?.length) return { role: 'user', content: [
      { type: 'text', text: message.content },
      ...message.media.map(media => ({ type: 'image' as const, image: Buffer.from(media.data, 'base64'), mediaType: media.mimeType })),
    ] };
    return { role: message.role, content: message.content };
  });
}

/** SDK provider/environment backend, without changing provider environment vars. */
export function createServeEnvBackend(provider: string, model: string): LLMBackend {
  return { async complete(request): Promise<LLMBackendResponse> {
    if (request.signal?.aborted) throw new Error('Cancelled');
    const target = request.target;
    const result = streamText({
      model: createModelProvider(target?.provider ?? provider, target?.id ?? model),
      messages: messagesOf(request.messages), temperature: request.temperature,
      maxOutputTokens: request.maxTokens, abortSignal: request.signal,
      tools: request.tools?.length ? Object.fromEntries(request.tools.map(tool => [tool.name, { description: tool.description, inputSchema: jsonSchema(tool.parameters) }])) : undefined,
    });
    let text = '';
    for await (const chunk of result.textStream) { text += chunk; request.onText?.(chunk); }
    const usage = await result.usage;
    const calls = await result.toolCalls;
    return { text, toolCalls: calls.map(call => ({ id: call.toolCallId, name: call.toolName, arguments: call.input as Record<string, unknown> })),
      finishReason: calls.length ? 'tool_use' : 'stop', usage: { inputTokens: usage.inputTokens ?? 0, outputTokens: usage.outputTokens ?? 0, totalTokens: usage.totalTokens ?? 0 } };
  } };
}
