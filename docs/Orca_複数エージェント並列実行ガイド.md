# Orca における複数エージェントの同時実行ガイド

> 作成日: 2026-12-08
> 対象環境: Windows / Orca 1.4.247（`orca` CLI）

## 同時実行は可能か？

**はい、可能です。** Orca の **orchestration（オーケストレーション）** 機能を使うと、複数の「ワーカーエージェント」を並列で起動し、それぞれにタスクを与えて結果を受け取ることができます。

---

## 1. 基本的な起動手順

```powershell
orca orchestration worker-start --spec "<タスクの内容>" --worktree current --agent <エージェントID>
```

- **1回の呼び出しで1つのワーカー**が起動します。独立したタスクごとにこのコマンドを並べて実行すれば、同時に複数のエージェントが動きます。
- 各ワーカーは独自の terminal / ワークスペースで Orca の監督（supervised）下で動作し、完了すると `worker_done` として結果が報告されます。

## 2. 使えるエージェント（`--agent` の値）

Orca で有効な TUI エージェント ID のいずれかを指定します。

| エージェント | 備考 |
|---|---|
| `claude` | Claude |
| `codex` | Codex |
| `cursor` | Cursor |
| `antigravity` | Antigravity |
| `use` | Use |
| `zcoded` | zcoded |
| `opencode` / `opencode2` | OpenCode |

**違うエージェントを混ぜることも、同じエージェントを複数起動することもできます**（例: 1つは `claude`、もうつは `codex` にレビューを依頼する、など）。

## 3. 主なオプション

| オプション | 説明 |
|---|---|
| `--spec "<task>"` / `--spec-file <path>` | タスクspec。自己完結（目的・変更内容・制約・完了の証拠を明記）するのが推奨 |
| `--worktree current` | 現在のワークスペースを使用 |
| `--worktree new-child` / `new-top-level` | 新規ワークスペースを作成（ファイルの取り合いが避けたい場合） |
| `--agent <id>` | 起動するエージェント |
| `--model <id>` | モデル指定（指定する場合のみ。`--effort` には `--model` が必須） |
| `--deps <json_array>` / `--parent <task_id>` | タスク間の依存関係（DAG）を組む |
| `--task-title <text>` | タスクの簡潔なタイトル |
| `--keep-open` | 完了後もワーカーのチャットを開いたままにする |
| `--on <server>` | 接続済みのリモート Orca サーバー上で実行 |

## 4. 並列実行のポイント

- **ワークスペースの衝突に注意**: `--worktree current` はあなたのワークスペースを共有します。複数エージェントが同じファイルを編集しそうな場合は、それぞれに新しいワークスペースを与えるのが安全です。

  ```powershell
  orca orchestration worker-start --spec "..." --worktree new-top-level --repo-id:<repoId> --name <short-name> --agent codex
  ```

  （repoId は `orca repo list --json` で取得）

- **タスクの分割**: 独立したタスクは並列で、依存するタスクは `--deps` で直列にすると効率的です。
- **通信・監視**:
  - メッセージ送信: `orca orchestration send --to dispatch:<dispatch_id> --subject "..." --body "..."`
  - 一覧・状態確認: `worker-list`, `worker-show`, `worker-read`
  - 停止: `worker-stop`
  - 判断ゲート（承認待ち）: `gate-create` / `gate-resolve`

## 5. 実運用での流れ

1. **起動**: オーケストレーター（coordinator）が `worker-start` で複数ワーカーを起動
2. **並列作業**: 各ワーカーが独立して作業し、完了すると結果（`worker_done`）や質問（`ask`）を通知
3. **報告**: Orca が結果を受け取るため呼び起こし（wake）、最終的にタスクごとの成果・証拠・未解決ブロックを報告