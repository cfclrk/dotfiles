function newenv --description "Destroy and re-create a venv"
    deactivate && rm -rf .venv && python -m venv .venv && source .venv/bin/activate.fish && pip install -U pip setuptools
end
