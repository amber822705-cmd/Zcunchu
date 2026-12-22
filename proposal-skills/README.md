# 科研申报写作 Skills

四个上游仓库通过固定版本 Git 子模块引用，复用已有 thesis-polish。未直接转载源码或上传 ZIP。请核对上游许可证，压缩包仅供获授权的本地使用。

```bash
git clone --recurse-submodules https://github.com/amber822705-cmd/Zcunchu.git
cd Zcunchu
python3 proposal-skills/manage_skills.py package
python3 proposal-skills/manage_skills.py install --scope user
```
已有仓库请先 git pull 并执行 git submodule update --init --recursive。安装后重启 Codex，调用 `$chinese-research-proposal-pipeline`。ChatGPT 新对话使用 [项目指令](CHATGPT_PROJECT_SETUP.md)。脚本尚未实际运行验证。
