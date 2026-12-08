async function post(path, payload) {
  const response = await fetch(path, {
    method: 'POST',
    headers: { 'Content-Type': 'application/json' },
    body: JSON.stringify(payload),
  });
  const result = await response.json();
  if (!response.ok) throw Object.assign(new Error(result.error ?? '요청에 실패했어요.'), { status: response.status });
  return result;
}

export const applyWorkflow = (config, credentials, sessionId) => post('/apply', { config, credentials, session_id: sessionId });
export const sendTurn = (message, sessionId) => post('/turn', { message, session_id: sessionId });
export const resetTurnHistory = sessionId => post('/reset', { session_id: sessionId });
export const listWorkspace = (sessionId, path) => post('/files', { session_id: sessionId, path });
export const readWorkspaceFile = (sessionId, path) => post('/file', { session_id: sessionId, path });
