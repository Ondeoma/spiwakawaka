# 開発用の環境変数（source scripts/dev-env.sh）。docker-compose.dev.yml の DB・ScalaS3 を使う
export DATABASE_URL=jdbc:postgresql://localhost:54455/spiwakawaka DATABASE_USER=spiwakawaka DATABASE_PASSWORD=spiwakawaka
# 画面は Vite（http://localhost:5205）から開く。API・Git（Smart HTTP）は :8126
export PUBLIC_URL=http://localhost:5205 HTTP_PORT=8126 GIT_URL=http://localhost:8126
export DEV_LOGIN=true
# 回数の制限（IP ごとの1分あたり）。手元ではすべての要求が 127.0.0.1 から来るので、開発中は緩める
export RATE_LIMIT_AUTH=${RATE_LIMIT_AUTH:-300} RATE_LIMIT_PUBLIC=${RATE_LIMIT_PUBLIC:-1000}
export S3_ENDPOINT=http://localhost:3925 S3_BUCKET=spiwakawaka S3_ACCESS_KEY=spiwakawaka S3_SECRET_KEY=spiwakawakaspiwakawaka
export GIT_CACHE_DIR=${GIT_CACHE_DIR:-/tmp/spiwakawaka-dev-cache}
# skea のタスクキーのリンク先（開発用の skea）
export SKEA_URL=http://localhost:8090
# CI のランナーの開発用の登録トークン（本番では画面で発行する）
export RUNNER_BOOTSTRAP_TOKEN=spw-dev-runner-registration-token
