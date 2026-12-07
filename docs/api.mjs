export async function sendTurn(message, sessionId) {
  const response = await fetch('/turn', {
    method: 'POST',
    headers: { 'Content-Type': 'application/json' },
    body: JSON.stringify(sessionId === null ? { message } : { message, session_id: sessionId }),
  });
  const result = await response.json();
  if (!response.ok) throw new Error(result.error ?? '실행에 실패했어요.');
  return result;
}
