#!/usr/bin/env bash
set -euo pipefail

# ---- 读事件 payload ----
EVENT=$(jq -r '.' "$EVENT_PATH")
ACTION=$(jq -r '.action // "-"' "$EVENT_PATH")

# ---- 按事件类型拼文本 ----
case "$EVENT_NAME" in
  pull_request)
    NUM=$(jq -r '.pull_request.number' "$EVENT_PATH")
    TTL=$(jq -r '.pull_request.title' "$EVENT_PATH")
    URL=$(jq -r '.pull_request.html_url' "$EVENT_PATH")
    case "$ACTION" in
      opened)  EMOJI="🆕"; TEXT="新 PR" ;;
      closed)
        if [ "$(jq -r '.pull_request.merged' "$EVENT_PATH")" = "true" ]; then
          EMOJI="🎉"; TEXT="PR 已合并"
        else
          EMOJI="❌"; TEXT="PR 被关闭"
        fi ;;
      *)       EMOJI="🔀"; TEXT="PR $ACTION" ;;
    esac
    LINE="$EMOJI $TEXT：#$NUM $TTL\n$REPO by @$ACTOR\n$URL"
    ;;
  issues)
    NUM=$(jq -r '.issue.number' "$EVENT_PATH")
    TTL=$(jq -r '.issue.title' "$EVENT_PATH")
    URL=$(jq -r '.issue.html_url' "$EVENT_PATH")
    LINE="📋 Issue $ACTION：#$NUM $TTL\n$REPO by @$ACTOR\n$URL"
    ;;
  release)
    TAG=$(jq -r '.release.tag_name' "$EVENT_PATH")
    URL=$(jq -r '.release.html_url' "$EVENT_PATH")
    LINE="🚀 Release 发布：$TAG\n$REPO\n$URL"
    ;;
  push)
    REF=$(jq -r '.ref' "$EVENT_PATH" | sed 's|refs/heads/||')
    CNT=$(jq -r '.commits | length' "$EVENT_PATH")
    LINE="📤 $ACTOR 推送到 $REPO / $REF（$CNT 个提交）\n$RUN_URL"
    ;;
  *)
    LINE="🔔 $REPO 触发 $EVENT_NAME / $ACTION by @$ACTOR\n$RUN_URL"
    ;;
esac

FULL="$MSG_TITLE\n$LINE"

# ---- 飞书签名（官方算法：HMAC-SHA256(key="ts\nsecret", data="") → base64）----
TS=$(date +%s)
if [ -n "${FEISHU_SECRET:-}" ]; then
  SIGN=$(printf '%s' "" | openssl dgst -sha256 -hmac "${TS}
${FEISHU_SECRET}" -binary | base64)
  SIGN_FIELD=",\"timestamp\":\"${TS}\",\"sign\":\"${SIGN}\""
else
  SIGN_FIELD=""
fi

# ---- 用 jq 安全构造 JSON，避免标题里有引号把 JSON 撑坏 ----
PAYLOAD=$(jq -n \
  --arg text "$FULL" \
  --arg ts "$TS" \
  --arg sign "${SIGN:-}" \
  '{
    msg_type: "text",
    content: { text: $text }
    + (if $sign != "" then { timestamp: $ts, sign: $sign } else {} end)
  }')

curl -sS -X POST -H 'Content-Type: application/json' \
  -d "$PAYLOAD" "$FEISHU_WEBHOOK" -o /tmp/feishu_resp -w '%{http_code}' > /tmp/feishu_code

CODE=$(cat /tmp/feishu_code)
if [ "$CODE" != "200" ]; then
  echo "::error::飞书推送失败 HTTP $CODE: $(cat /tmp/feishu_resp)"
  exit 1
fi
echo "飞书推送成功"