#!/usr/bin/env bash
set -euo pipefail

# ============================================================
# 必需变量校验
# ============================================================
: "${FEISHU_WEBHOOK:?FEISHU_WEBHOOK 未设置}"
: "${EVENT_NAME:?EVENT_NAME 未设置}"
: "${EVENT_PATH:?EVENT_PATH 未设置}"

FEISHU_SECRET="${FEISHU_SECRET:-}"
MSG_TITLE="${MSG_TITLE:-GitHub}"
REPO="${REPO:-unknown}"
ACTOR="${ACTOR:-unknown}"
RUN_URL="${RUN_URL:-}"
MENTION_USER="${MENTION_USER:-}"
FEISHU_OPEN_ID="${FEISHU_OPEN_ID:-}"
IGNORE_BOTS="${IGNORE_BOTS:-true}"
NOTIFY_WORKFLOW_SUCCESS="${NOTIFY_WORKFLOW_SUCCESS:-false}"

ACTION_TYPE=$(jq -r '.action // "-"' "$EVENT_PATH" 2>/dev/null || echo "-")

# ============================================================
# 工具函数：正文压成单行 + 截断，避免刷屏
# ============================================================
trim_body() {
  local s
  s=$(printf '%s' "$1" | tr '\r\n\t' '   ' | sed 's/  */ /g')
  s="${s# }"; s="${s% }"
  printf '%s' "${s:0:300}"
}

# ============================================================
# 抽取评论上下文（供 @ 过滤和消息体使用）
# ============================================================
COMMENT_BODY=""
COMMENT_URL=""
COMMENT_AUTHOR=""
COMMENT_AUTHOR_TYPE=""
CTX_KIND=""
CTX_NUM=""
CTX_TITLE=""
CTX_URL=""

case "$EVENT_NAME" in
  issue_comment)
    # 注意：PR 的普通对话评论也走 issue_comment 事件
    COMMENT_BODY=$(jq -r '.comment.body // ""' "$EVENT_PATH")
    COMMENT_URL=$(jq -r '.comment.html_url // ""' "$EVENT_PATH")
    COMMENT_AUTHOR=$(jq -r '.comment.user.login // "?"' "$EVENT_PATH")
    COMMENT_AUTHOR_TYPE=$(jq -r '.comment.user.type // "User"' "$EVENT_PATH")
    CTX_NUM=$(jq -r '.issue.number // ""' "$EVENT_PATH")
    CTX_TITLE=$(jq -r '.issue.title // ""' "$EVENT_PATH")
    CTX_URL=$(jq -r '.issue.html_url // ""' "$EVENT_PATH")
    if jq -e '.issue.pull_request != null' "$EVENT_PATH" >/dev/null 2>&1; then
      CTX_KIND="PR"
    else
      CTX_KIND="Issue"
    fi
    ;;
  pull_request_review_comment)
    COMMENT_BODY=$(jq -r '.comment.body // ""' "$EVENT_PATH")
    COMMENT_URL=$(jq -r '.comment.html_url // ""' "$EVENT_PATH")
    COMMENT_AUTHOR=$(jq -r '.comment.user.login // "?"' "$EVENT_PATH")
    COMMENT_AUTHOR_TYPE=$(jq -r '.comment.user.type // "User"' "$EVENT_PATH")
    CTX_KIND="PR"
    CTX_NUM=$(jq -r '.pull_request.number // ""' "$EVENT_PATH")
    CTX_TITLE=$(jq -r '.pull_request.title // ""' "$EVENT_PATH")
    CTX_URL=$(jq -r '.pull_request.html_url // ""' "$EVENT_PATH")
    ;;
  pull_request_review)
    COMMENT_BODY=$(jq -r '.review.body // ""' "$EVENT_PATH")
    COMMENT_URL=$(jq -r '.review.html_url // ""' "$EVENT_PATH")
    COMMENT_AUTHOR=$(jq -r '.review.user.login // "?"' "$EVENT_PATH")
    COMMENT_AUTHOR_TYPE=$(jq -r '.review.user.type // "User"' "$EVENT_PATH")
    CTX_KIND="PR"
    CTX_NUM=$(jq -r '.pull_request.number // ""' "$EVENT_PATH")
    CTX_TITLE=$(jq -r '.pull_request.title // ""' "$EVENT_PATH")
    CTX_URL=$(jq -r '.pull_request.html_url // ""' "$EVENT_PATH")
    ;;
esac

# ============================================================
# 评论类事件：Bot 过滤 + @ 过滤
# ============================================================
IS_COMMENT_EVENT=false
case "$EVENT_NAME" in
  issue_comment|pull_request_review_comment|pull_request_review)
    IS_COMMENT_EVENT=true ;;
esac

if [ "$IS_COMMENT_EVENT" = true ]; then
  if [ "$IGNORE_BOTS" = "true" ] && [ "$COMMENT_AUTHOR_TYPE" = "Bot" ]; then
    echo "评论来自 Bot（${COMMENT_AUTHOR}），跳过"
    exit 0
  fi

  if [ -n "$MENTION_USER" ]; then
    # 词边界：@wuleo 不能误命中 @wuleoabc
    if ! printf '%s' "$COMMENT_BODY" | grep -qiE "@${MENTION_USER}([^A-Za-z0-9_-]|$)"; then
      echo "未 @${MENTION_USER}，跳过（event=${EVENT_NAME}, author=${COMMENT_AUTHOR}）"
      exit 0
    fi
    echo "命中 @${MENTION_USER}，准备推送"
  fi
fi

# ============================================================
# 组装消息正文
# ============================================================
case "$EVENT_NAME" in
  issue_comment|pull_request_review_comment|pull_request_review)
    EXCERPT=$(trim_body "$COMMENT_BODY")
    [ -z "$EXCERPT" ] && EXCERPT="（无正文）"
    if [ "$EVENT_NAME" = "pull_request_review" ]; then
      REVIEW_STATE=$(jq -r '.review.state // ""' "$EVENT_PATH")
      case "$REVIEW_STATE" in
        approved)          EMOJI="👍"; DESC="Review 通过" ;;
        changes_requested) EMOJI="🔧"; DESC="Review 要求修改" ;;
        commented)         EMOJI="💬"; DESC="Review 留言" ;;
        *)                 EMOJI="💬"; DESC="Review ${REVIEW_STATE}" ;;
      esac
    else
      EMOJI="💬"; DESC="评论"
    fi
    LINE="${EMOJI} @${MENTION_USER:-你} 在 ${CTX_KIND} #${CTX_NUM} 被提到
${CTX_TITLE}
@${COMMENT_AUTHOR}：${EXCERPT}
${COMMENT_URL:-$CTX_URL}"
    ;;

  push)
    BRANCH=$(jq -r '.ref // ""' "$EVENT_PATH" | sed 's|^refs/heads/||')
    COUNT=$(jq -r '(.commits // []) | length' "$EVENT_PATH")
    FIRST_MSG=$(jq -r '.head_commit.message // ""' "$EVENT_PATH" | awk 'NR==1')
    PUSHER=$(jq -r '.pusher.name // .sender.login // "?"' "$EVENT_PATH")
    LINE="📤 推送 · ${BRANCH} · ${COUNT} 个提交
${FIRST_MSG}
${REPO} by @${PUSHER}
${RUN_URL}"
    ;;

  pull_request)
    NUM=$(jq -r '.pull_request.number' "$EVENT_PATH")
    TITLE=$(jq -r '.pull_request.title' "$EVENT_PATH")
    URL=$(jq -r '.pull_request.html_url' "$EVENT_PATH")
    AUTHOR=$(jq -r '.pull_request.user.login' "$EVENT_PATH")
    MERGED=$(jq -r '.pull_request.merged // false' "$EVENT_PATH")
    DRAFT=$(jq -r '.pull_request.draft // false' "$EVENT_PATH")
    COMMITS=$(jq -r '.pull_request.commits // 0' "$EVENT_PATH")
    BASE=$(jq -r '.pull_request.base.ref // ""' "$EVENT_PATH")
    case "$ACTION_TYPE" in
      opened)
        if [ "$DRAFT" = "true" ]; then EMOJI="📝"; DESC="新 Draft PR"
        else EMOJI="🆕"; DESC="新 PR"; fi ;;
      reopened)         EMOJI="🔁"; DESC="PR 重新打开" ;;
      ready_for_review) EMOJI="👀"; DESC="PR 待评审" ;;
      synchronize)      EMOJI="🔄"; DESC="PR 有新提交（共 ${COMMITS} 个）" ;;
      closed)
        if [ "$MERGED" = "true" ]; then EMOJI="🎉"; DESC="PR 已合并到 ${BASE}"
        else EMOJI="❌"; DESC="PR 被关闭"; fi ;;
      *)                EMOJI="🔀"; DESC="PR ${ACTION_TYPE}" ;;
    esac
    LINE="${EMOJI} ${DESC} #${NUM}
${TITLE}
${REPO} by @${AUTHOR}
${URL}"
    ;;

  issues)
    NUM=$(jq -r '.issue.number' "$EVENT_PATH")
    TITLE=$(jq -r '.issue.title' "$EVENT_PATH")
    URL=$(jq -r '.issue.html_url' "$EVENT_PATH")
    AUTHOR=$(jq -r '.issue.user.login' "$EVENT_PATH")
    case "$ACTION_TYPE" in
      opened)   EMOJI="📋"; DESC="新 Issue" ;;
      reopened) EMOJI="🔁"; DESC="Issue 重开" ;;
      closed)   EMOJI="✅"; DESC="Issue 关闭" ;;
      *)        EMOJI="📋"; DESC="Issue ${ACTION_TYPE}" ;;
    esac
    LINE="${EMOJI} ${DESC} #${NUM}
${TITLE}
${REPO} by @${AUTHOR}
${URL}"
    ;;

  release)
    TAG=$(jq -r '.release.tag_name' "$EVENT_PATH")
    NAME=$(jq -r '.release.name // ""' "$EVENT_PATH")
    URL=$(jq -r '.release.html_url' "$EVENT_PATH")
    PRE=$(jq -r '.release.prerelease // false' "$EVENT_PATH")
    if [ "$PRE" = "true" ]; then EMOJI="🧪"; DESC="预发布"
    else EMOJI="🚀"; DESC="正式发布"; fi
    LINE="${EMOJI} ${DESC} ${TAG}
${NAME}
${REPO}
${URL}"
    ;;

  workflow_run)
    WF_NAME=$(jq -r '.workflow_run.name // "workflow"' "$EVENT_PATH")
    CONCLUSION=$(jq -r '.workflow_run.conclusion // "unknown"' "$EVENT_PATH")
    WF_URL=$(jq -r '.workflow_run.html_url // ""' "$EVENT_PATH")
    BRANCH=$(jq -r '.workflow_run.head_branch // ""' "$EVENT_PATH")
    TRIGGER=$(jq -r '.workflow_run.event // ""' "$EVENT_PATH")
    RUN_NO=$(jq -r '.workflow_run.run_number // ""' "$EVENT_PATH")
    HEAD_SHA=$(jq -r '.workflow_run.head_sha // ""' "$EVENT_PATH" | cut -c1-7)

    if [ "$CONCLUSION" = "success" ] && [ "$NOTIFY_WORKFLOW_SUCCESS" != "true" ]; then
      echo "workflow ${WF_NAME} 成功，按配置不推送"
      exit 0
    fi

    case "$CONCLUSION" in
      failure)   EMOJI="❌"; DESC="失败" ;;
      timed_out) EMOJI="⏱️"; DESC="超时" ;;
      cancelled) EMOJI="⚪"; DESC="被取消" ;;
      success)   EMOJI="✅"; DESC="成功" ;;
      *)         EMOJI="⚠️"; DESC="$CONCLUSION" ;;
    esac
    LINE="${EMOJI} Workflow ${DESC}：${WF_NAME}
分支 ${BRANCH} · 第 ${RUN_NO} 次 · ${HEAD_SHA} · 触发于 ${TRIGGER}
${REPO}
${WF_URL}"
    ;;

  *)
    LINE="🔔 ${EVENT_NAME} / ${ACTION_TYPE}
${REPO} by @${ACTOR}
${RUN_URL}"
    ;;
esac

# ============================================================
# 飞书 @ 人（可选）
# ============================================================
AT_PREFIX=""
if [ -n "$FEISHU_OPEN_ID" ]; then
  AT_PREFIX="<at user_id=\"${FEISHU_OPEN_ID}\"></at> "
fi

FULL_TEXT="${MSG_TITLE}
${AT_PREFIX}${LINE}"

# ============================================================
# 飞书签名
# 算法：HMAC-SHA256(key = "时间戳\n密钥", data = 空串) → Base64
# 用 node 计算，避开 openssl -hmac 处理多行 key 的版本差异
# ============================================================
TS=$(date +%s)
if [ -n "$FEISHU_SECRET" ]; then
  SIGN=$(node -e '
    const crypto = require("crypto");
    const [ts, secret] = process.argv.slice(1);
    process.stdout.write(
      crypto.createHmac("sha256", ts + "\n" + secret).update("").digest("base64")
    );
  ' "$TS" "$FEISHU_SECRET")
else
  SIGN=""
fi

# ============================================================
# 构造并发送
# ============================================================
PAYLOAD=$(jq -n \
  --arg text "$FULL_TEXT" \
  --arg ts   "$TS" \
  --arg sign "$SIGN" \
  '{
    msg_type: "text",
    content: { text: $text }
  } + (if $sign != "" then { timestamp: $ts, sign: $sign } else {} end)')

RESP_FILE=$(mktemp)
trap 'rm -f "$RESP_FILE"' EXIT

HTTP_CODE=$(curl -sS -o "$RESP_FILE" -w '%{http_code}' \
  -X POST -H 'Content-Type: application/json' \
  -d "$PAYLOAD" "$FEISHU_WEBHOOK" || echo "000")

BODY=$(cat "$RESP_FILE")
echo "飞书响应 HTTP ${HTTP_CODE}: ${BODY}"

FEISHU_CODE=$(printf '%s' "$BODY" | jq -r '.code // -1' 2>/dev/null || echo "-1")

if [ "$HTTP_CODE" != "200" ] || [ "$FEISHU_CODE" != "0" ]; then
  echo "::error::飞书推送失败 http=${HTTP_CODE} code=${FEISHU_CODE} body=${BODY}"
  exit 1
fi

echo "飞书推送成功（code=0）"