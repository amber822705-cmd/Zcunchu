# 上游静态核验报告

核验日期：2026-12-23。通过 GitHub API 读取各仓库默认分支、固定 commit tree、SKILL.md 与可见 LICENSE/README、依赖清单和主脚本导入；未执行任何第三方脚本。固定版本为 Git commit（非猜测 tag），SKILL.md Git blob SHA 见 lock。公开仓库不等于开源授权。

## direct-citation-assistant
- [SKILL.md 固定版本](https://github.com/xiaolinzi000/direct-citation-assistant/blob/dd8d6c16a68a8553718b993fa1986c5afcfb9918/SKILL.md)；commit `dd8d6c16a68a8553718b993fa1986c5afcfb9918`；blob `08c6e11acd89ac2cfe2dc95a2868bffa13639eb2`。
- 许可证：NOASSERTION；README explicitly requests author permission for use/redistribution; no LICENSE found。不复制、不执行、需作者授权。
- 依赖（静态声明及主要脚本 import）：Python 3.8+; lxml; demo python-docx; optional pypdf/pypinyin; Crossref/PubMed/OpenAlex; Word。
- 实现与限制：Hyperlink + bookmark; script rerun renumbers; not Zotero。
- 存档方式：reference-only。

## zotero-cite
- [SKILL.md 固定版本](https://github.com/xuan-wei/zotero-cite-skill/blob/07b2a4016cc359b898d1558b5af739ab6c22e035/SKILL.md)；commit `07b2a4016cc359b898d1558b5af739ab6c22e035`；blob `f9659c0e9500bcc446e0e3308efa96bb86c9bbc1`。
- 许可证：NOASSERTION；No LICENSE or license statement located; reference only。不复制、不执行、需作者授权。
- 依赖（静态声明及主要脚本 import）：Python + python-docx; Zotero Desktop local API :23119, Zotero MCP (ZOTERO_LOCAL, ZOTERO_API_KEY, ZOTERO_LIBRARY_ID); Word plugin。
- 实现与限制：ADDIN ZOTERO_ITEM / ZOTERO_BIBL; source appends new paragraphs, APA preview, personal user URI only; no actual refresh test。
- 存档方式：reference-only。

## zotero-citation
- [SKILL.md 固定版本](https://github.com/ZLHad/agent-skills/blob/d1af98cecf6ed14a69e402e0ede6fa93681206bb/claude-code-skills/zotero-citation/SKILL.md)；commit `d1af98cecf6ed14a69e402e0ede6fa93681206bb`；blob `de5f76bf7c219247919e2bcc2ca1c2a3d61b06e9`。
- 许可证：MIT；MIT root LICENSE。[LICENSE](https://github.com/ZLHad/agent-skills/blob/d1af98cecf6ed14a69e402e0ede6fa93681206bb/LICENSE)。
- 依赖（静态声明及主要脚本 import）：Zotero Desktop local API enabled, curl/Python; pdftotext optional; Claude-style tools。
- 实现与限制：Zotero library metadata/abstract matching; Reference text or BibTeX; no live Word fields。
- 存档方式：submodule。

## citation-management
- [SKILL.md 固定版本](https://github.com/muye1112/skill/blob/fa7df033b3d51e2f8774f51a83e91b5aeecd4e55/skills/citation-management/SKILL.md)；commit `fa7df033b3d51e2f8774f51a83e91b5aeecd4e55`；blob `c7c34947426eededca6e69f7045e9159a6d53f40`。
- 许可证：MIT；MIT root LICENSE + SKILL.md。[LICENSE](https://github.com/muye1112/skill/blob/fa7df033b3d51e2f8774f51a83e91b5aeecd4e55/LICENSE)。
- 依赖（静态声明及主要脚本 import）：Python 3.9+, requests; optional scholarly; network OpenAlex/Crossref/PubMed/arXiv/DataCite; optional NCBI_EMAIL/API_KEY。
- 实现与限制：Metadata retrieval, DOI→BibTeX, validation; no Word insertion。
- 存档方式：submodule。

## chinese-reference-formatter-skill
- [SKILL.md 固定版本](https://github.com/Zechang-Xiong/chinese-reference-formatter-skill/blob/85ff8fb75334bd16fb2280e18c709764eaf5abfd/SKILL.md)；commit `85ff8fb75334bd16fb2280e18c709764eaf5abfd`；blob `e5c4921dae04a91d09a180a7299b24bd86f17e77`。
- 许可证：MIT；MIT root LICENSE。[LICENSE](https://github.com/Zechang-Xiong/chinese-reference-formatter-skill/blob/85ff8fb75334bd16fb2280e18c709764eaf5abfd/LICENSE)。
- 依赖（静态声明及主要脚本 import）：Python 3.9+ stdlib; agent web/files; dev pytest, PyYAML, pybtex。
- 实现与限制：Common GB/T 7714 templates, BibTeX; not complete 2015/2025 conformance or live fields。
- 存档方式：submodule。

## bibtex-literature-review
- [SKILL.md 固定版本](https://github.com/stephenlzc/bibtex-literature-review/blob/cdc80ba36dc46ab8ebf76f2c1d83fb989a318376/SKILL.md)；commit `cdc80ba36dc46ab8ebf76f2c1d83fb989a318376`；blob `d2dfdd177d140b6585fd515044af9aec5abc1f1f`。
- 许可证：MIT；MIT root LICENSE。[LICENSE](https://github.com/stephenlzc/bibtex-literature-review/blob/cdc80ba36dc46ab8ebf76f2c1d83fb989a318376/LICENSE)。
- 依赖（静态声明及主要脚本 import）：Python; python-docx, lxml; Word for actual REF/page checks。
- 实现与限制：Word REF + bookmarks, automatic bibliography paragraph numbering; not Zotero。
- 存档方式：submodule。

## scipilot-cite-skill
- [SKILL.md 固定版本](https://github.com/Haojae/scipilot-cite-skill/blob/413bb87da59c8528851134f03016d137a4bf7c78/SKILL.md)；commit `413bb87da59c8528851134f03016d137a4bf7c78`；blob `526dee566dd736346bdc9dfa4d71849f5395e697`。
- 许可证：MIT；MIT root LICENSE。[LICENSE](https://github.com/Haojae/scipilot-cite-skill/blob/413bb87da59c8528851134f03016d137a4bf7c78/LICENSE)。
- 依赖（静态声明及主要脚本 import）：Python 3.9+ recommended; requests>=2.31.0, python-docx>=1.1.0, python-Levenshtein>=0.23.0; Semantic Scholar/OpenAlex/Crossref。
- 实现与限制：Word plain [N], LaTeX cite; metadata audit != claim evidence。
- 存档方式：submodule。

## 关键风险与验证边界
- zotero-cite 的实际脚本调用 doc.add_paragraph()，既有输入存在也不会原位定位；缓存默认 APA，个人用户 URI，不证明群组库或学校 CSL 可用。缺失输入路径可能新建文档。只记录其固定来源；官方插件优先。
- direct-citation-assistant README 明确未指定许可且要求使用/二次分发联系作者；其摘要 token 覆盖率仅能筛查，不能证明证据支持。不得默认采用。
- zotero-citation 主要匹配摘要，产物为 Reference/BibTeX，不产生 Zotero 动态 Word 字段。
- citation-management 的 SKILL.md 标记 v2.0；formatter 标记 v1.1.1，明确不保证完整 2015/2025 国标；SciPilot 的 Word [N] 是文本，其真实性审计不等同于全文论断核验。
- 依赖版本/外部 API 可用性、所有脚本安全性和端到端行为未验证；许可证基于固定提交所见声明，不是法律意见。五个 MIT 子模块保留原仓库和原许可，不向公开仓库写入上游源码副本。
- 本次只运行自编 manage_skills.py 的 list、pipeline-only install/package、ZIP 完整性、拒绝覆盖测试；未运行第三方依赖安装或脚本，未测试真实 Zotero/Word、真实论文文献或五个子模块完整下载打包。未原生安装到 ChatGPT/用户本机。
