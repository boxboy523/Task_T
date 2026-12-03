// Swap the sendTurn import in app.mjs to replace this mock with an HTTP adapter.
// Input: { message, level, model, toolEnabled, history }
// Output: { events, reply: { content, level } } or { events, error }
export async function sendTurn({ message, level, model, toolEnabled, history }) {
  const effectiveLevel = level === 'Private' || history.some(entry => entry.level === 'Private')
    ? 'Private' : 'Public';
  const events = [{ edge: 'input', text: `Chat UI → 에이전트 · ${effectiveLevel}` }];
  if (effectiveLevel === 'Private' && model === 'cloud') {
    const error = 'Private 대화는 클라우드 모델에 전송할 수 없어요.';
    events.push({ edge: 'model', blocked: true, text: error });
    return { events, error };
  }

  events.push({ edge: 'model', text: `에이전트 → ${model === 'local' ? '로컬' : '클라우드'} 모델` });
  const sum = message.match(/(?:^|\s)(-?\d{1,8})\s*\+\s*(-?\d{1,8})(?!\d)/);
  let content = `모의 답변입니다. 이번 요청에는 이전 대화 메시지 ${history.length}개와 새 메시지 1개가 포함되었어요.`;
  if (sum && toolEnabled) {
    const a = Number(sum[1]);
    const b = Number(sum[2]);
    events.push({ edge: 'tool', text: `Core 허용 · adder(${a}, ${b}) → ${a + b}` });
    events.push({ edge: 'model', text: '도구 결과를 모델에 전달 · 최종 답변 생성' });
    content = `${a} + ${b} = ${a + b}입니다.`;
  } else if (sum) {
    content = 'adder가 연결되지 않아 도구를 실행하지 않았어요.';
  }
  events.push({ edge: 'output', text: '에이전트 → Chat UI · 답변 표시' });
  return { events, reply: { content, level: effectiveLevel } };
}
