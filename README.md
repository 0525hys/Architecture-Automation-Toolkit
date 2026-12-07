# Architecture Automation Toolkit

Architectural design automation utilities developed through practical architecture and urban-design workflows. The goal is to make repetitive drafting tasks easier, particularly for macOS AutoCAD users.

## Tools

| Tool | Commands | Target environment |
| --- | --- | --- |
| MultiPlot for Mac | `PPP` | AutoCAD 2026 for macOS |
| ClipCopy 1.2 | `CC`, `CV` | AutoCAD for macOS and Windows (as designed) |

### MultiPlot for Mac

- Register a representative drawing frame by block name and discover matching frames.
- Select drawing frames, configure plot settings, and save individual PDF files.
- Manage plotting preferences through a built-in AutoCAD dialog.
- Supports batch processing of drawings and drawing/layout operations.

Use `APPLOAD` to load `autocad/multiplot/MultiPlotMac.lsp`, then enter `PPP`.

The current source produces individual PDFs; PDF merging is not advertised. Korean UI labels are included.

### ClipCopy

- Copy geometry inside a circle or simple closed straight-sided polygon.
- Preserve supported group relationships.
- Paste into a destination drawing at the original world coordinates or at a selected placement point.

Use `APPLOAD` to load `autocad/clipcopy/ClipCopy.lsp` in the source and destination drawings. In Model space, ensure UNDO Control is set to All. Run `CC` to select or draw a boundary; run `CV` to paste within the same AutoCAD session. ClipCopy uses a temporary DWG.

## Development status

This repository contains the current development versions of both utilities. Runtime behavior has not been independently re-tested for this publication package. Compatibility with all AutoCAD releases, drawing elements and plot configurations is not guaranteed. Back up drawings and test on copies before using these tools on important projects.

## 한국어

건축·도시설계 작업에서 반복되는 CAD 출력과 도면 편집을 자동화하기 위한 도구 모음입니다.

- **MultiPlot for Mac:** AutoCAD 2026 Mac용 다중 도면 출력. `APPLOAD`로 설치 후 `PPP` 실행.
- **ClipCopy:** 경계 내부의 객체와 지원되는 그룹 정보를 복사하는 도구. `CC`로 복사하고 `CV`로 붙여넣기.

오류를 발견한 경우 AutoCAD 버전, 운영체제, 재현 절차를 포함하여 이슈를 등록해 주세요. 실제 설계 도면이나 기밀 자료는 공개 이슈에 첨부하지 마세요.

AutoCAD is a product of Autodesk. This independent toolkit is not affiliated with or endorsed by Autodesk.
