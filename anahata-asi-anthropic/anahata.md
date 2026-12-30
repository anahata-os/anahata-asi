/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
# Anahata ASI Anthropic Provider (`anahata-asi-anthropic`)

> [!IMPORTANT]
> This file is an extension of the `anahata.md` in the parent project. Always keep the root `anahata.md` in context as it contains the master Coding Principles and Javadoc Standards.

## 1. Purpose & Scope
This module provides the native adapter for the Anthropic Messages API (`/v1/messages`) and Anthropic-compatible endpoints:
- **`uno.anahata.asi.anthropic`**: `AnthropicProvider`, `AnthropicModel`, `AnthropicMessage`, `AnthropicResponse`, and `adapter.AnthropicContentAdapter` (streaming SSE, thinking/signature blocks, prompt caching, and tool calling).
- **`uno.anahata.asi.minimax`**: `MinimaxAnthropicProvider` targeting `https://api.minimax.io/anthropic/v1` (MiniMax M2.x models with `thinking` / `signature` blocks).

## 2. Dependencies
- Depends strictly on `anahata-asi-core` (pure JDK `HttpClient` — zero third-party SDK dependencies).

Força Barça!
