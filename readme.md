# Blockchain simplificada em Haskell

**Disciplina:** Tópicos Especiais de Informática
**Curso:** Análise e Desenvolvimento de Sistemas — Fatec Rubens Lara (Baixada Santista)

**Integrantes:** Giulia Lain Sansanoski Rodrigues · Isabel Tavora Nunes · Isabelle de Oliveira Jorge Fonseca · Lauren Amici Garcia · Lorena Barcellos de Sousa

## O que o programa faz

Implementa, em um único arquivo (`Main.hs`) e **sem bibliotecas externas** (apenas GHC e bibliotecas que o acompanham):

1. **SHA-256 escrito à mão** (FIPS 180-4), validado com os vetores de teste `""` e `"abc"`.
2. **Blocos encadeados**: cada bloco guarda o hash do anterior (`previousHash`).
3. **Prova de trabalho (PoW)**: o `nonce` é incrementado até o hash começar com N zeros hexadecimais.
4. **Verificação de integridade**: recalcula hashes, confere os elos e a prova de trabalho, e lista todos os erros.
5. **Simulação de ataque**: altera uma transação, mostra a detecção e mostra por que "recalcular o hash" não basta.
6. **Saldos**: calcula o saldo de cada participante a partir das transações da cadeia.

## Como compilar e executar

Requisito: [GHC](https://www.haskell.org/ghcup/) (testado com GHC 9.4).

```bash
ghc -O2 Main.hs -o blockchain
./blockchain          # no Windows: blockchain.exe
```

Ou, sem compilar:

```bash
runghc Main.hs
```

A dificuldade está em `difficulty` (padrão 3). Valores maiores (4, 5) deixam a mineração visivelmente mais lenta — bom para demonstrar o custo da PoW.

## Mapa do código

| Seção | Funções principais |
|---|---|
| Tipos | `Transaction`, `Block`, `Blockchain` |
| SHA-256 | `padMessage`, `schedule`, `compress`, `sha256` |
| Hash do bloco | `blockPayload`, `calculateHash` |
| Mineração | `meetsDifficulty`, `mineBlock`, `genesisBlock` |
| Cadeia | `newBlockchain`, `addBlock` |
| Validação | `validateBlock`, `validateChain`, `isValidChain` |
| Ataque | `tamperTransaction`, `rehashBlock` |
| Saldos | `computeBalances`, `overdrawn` |

