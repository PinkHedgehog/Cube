#!/usr/bin/env bash
# assuming we are in Cube/termux
termux_dir=$(pwd)
if [[ -f "deploy.sh" && -f "run_termux.sh" && -f "cube_web.py" ]]; then
    project_dir=$(realpath $termux_dir/..)
else
    echo "Not in deploy directory!" >&2
    exit 1
fi

mkdir -p ~/.shortcuts/tasks

cat > ~/.shortcuts/tasks/CubeWeb <<'EOF'
#!/data/data/com.termux/files/usr/bin/bash
exec python "$project_dir/termux/cube_web.py"
EOF
chmod 700 ~/.shortcuts/tasks/CubeWeb

cat > ~/.shortcuts/tasks/CubeText <<'EOF'
#!/data/data/com.termux/files/usr/bin/bash
exec python "$project_dir/termux/run_termux.sh"
EOF
chmod 700 ~/.shortcuts/tasks/CubeText


