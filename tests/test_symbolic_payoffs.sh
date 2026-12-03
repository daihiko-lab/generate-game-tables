#!/usr/bin/env bash
# 文字列の利得と nash_cells の動作を、実際にスクリプトを回して確かめる。
#
#   ./tests/test_symbolic_payoffs.sh
#
# 失敗があれば非0で終わる。出力先は一時ディレクトリ (リポジトリの output/ には書かない)。
set -uo pipefail
# data.table と flextable の libomp が二重に読み込まれる環境 (macOS + Homebrew R) の回避策。
export KMP_DUPLICATE_LIB_OK=TRUE

root="$(cd "$(dirname "$0")/.." && pwd)"
script="$root/generate_game_tables.R"
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
fail=0

# $1: 名前, $2: 設定 JSON 本体, $3: 終了コードの期待 (0/1), $4: 出力に含まれるべき文字列 (空なら省略)
run_case() {
    local name="$1" body="$2" want_status="$3" want_text="$4"
    local cfg="$tmp/$name.json"
    printf '%s' "$body" > "$cfg"
    local out status
    out="$(Rscript "$script" --settings-json="$cfg" 2>&1)"
    status=$?
    if [[ "$status" -ne 0 ]]; then status=1; else status=0; fi
    if [[ "$status" != "$want_status" ]]; then
        echo "FAIL $name: exit $status, expected $want_status"; echo "$out" | tail -5; fail=1; return
    fi
    if [[ -n "$want_text" ]] && ! grep -qF -- "$want_text" <<<"$out"; then
        echo "FAIL $name: output lacks: $want_text"; echo "$out" | tail -5; fail=1; return
    fi
    echo "ok   $name"
}

base='"enabled": true, "file_prefix": "t", "save_images": true,
 "player_labels": {"left": "P1", "top": "P2"}, "strategies": ["Low","Med","High"],
 "cell_annotations_enabled": false, "cell_annotations": [], "output_dir": "'"$tmp"'",
 "font_families": null'
sym='"payoff_matrix": [["L","L"],["L",5],["L","H"],[5,"L"],[5,5],[0,0],["H","L"],[0,0],[0,0]]'
num='"payoff_matrix": [[4,4],[4,5],[4,6],[5,4],[5,5],[0,0],[6,4],[0,0],[0,0]]'

# 1. 文字列の利得で nash_cells がなければ、計算できないと止まる
run_case symbolic_no_cells "{$base, \"calculate_nash\": true, $sym}" 1 "nash_cells"

# 2. 文字列の利得で nash_cells が範囲外なら止まる
run_case symbolic_out_of_range "{$base, \"calculate_nash\": true, $sym, \"nash_cells\": [[4,1]]}" 1 "outside"

# 3. 文字列の利得で nash_cells が正しければ成功し、ハイライトの出典を表示する
run_case symbolic_with_cells "{$base, \"calculate_nash\": true, $sym, \"nash_cells\": [[1,3],[2,2],[3,1]]}" 0 "from nash_cells"

# 4. nash_cells が空なら、エラーにならず均衡なしと表示する
run_case symbolic_empty_cells "{$base, \"calculate_nash\": true, $sym, \"nash_cells\": []}" 0 "No Nash equilibrium exists"

# 5. 数値の利得 (4/5/6) は従来どおり計算して成功する
run_case numeric_calculated "{$base, \"calculate_nash\": true, $num}" 0 "Calculating Nash equilibrium"

# 6. calculate_nash が false なら、nash_cells があっても見出しはハイライトの出典にしない
run_case symbolic_nash_off "{$base, \"calculate_nash\": false, $sym, \"nash_cells\": [[1,3]]}" 0 "Nash equilibrium calculation was skipped"

exit $fail
