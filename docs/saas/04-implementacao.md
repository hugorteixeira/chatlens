# Implementação do SaaS Chatlens

Entrega local em 02/10/2026. Backend e frontend implementados em `saas/`, com uso pessoal e profissional atendidos pelas mesmas funcionalidades. A biblioteca R permanece na raiz. Instalação e execução são diretas no Linux, **sem Docker**.

## Estrutura entregue

- `saas/api`: Django/DRF, PostgreSQL, autenticação, autorização por workspace, configurações, contatos, importações, prompts, consumo, billing, administração, exclusão e exportação. Contrato OpenAPI versionado no repositório.
- `saas/runtime`: adaptador R por subprocesso e instalação privada das bibliotecas. Chamadas usam a Chatlens existente; a aplicação não reimplementa o parser WhatsApp ou o processamento de mídia.
- `saas/web`: React/TypeScript, interface responsiva em português, organização pessoal/profissional, leitura com busca, análise com evidências, linha do tempo, consumo e administração.
- `run-app.sh`: setup, inicialização (com abertura automática no Chromium), parada, status, logs, testes, leitura de e-mail local e concessão explícita de papel administrativo.
- `saas/ops`: exemplos de Gunicorn, systemd e proxy para operação sem Vite. São arquivos de instalação; não foram ativados como serviços desta máquina.

São um processo HTTP, dois supervisores, subprocessos R isolados e PostgreSQL. Não foram adicionados Redis, broker ou infraestrutura distribuída. Os arquivos privados ficam em volume local persistente. Python e JavaScript têm lockfiles; cada runtime R tem biblioteca própria.

## Funcionalidades verificadas

- Cadastro, verificação de e-mail, login com senha, logout, recuperação de senha, revogação de sessões e exclusão de conta. Contatos são diferentes dos usuários do SaaS. Workspaces têm owner/member/viewer, membros e configurações próprias.
- Múltiplos ZIPs Android, seleção do TXT, fuso e formato de data, validação de arquivos e limite de uso. Cada importação gera um snapshot separado; exportações sobrepostas não são fundidas automaticamente.
- Mensagens paginadas, busca, mídia, downloads privados, exportação NDJSON, contagem diária e participação. O gráfico descreve atividade; não afirma medir sentimento.
- Transcrição, descrição de imagem, pseudônimos, reaproveitamento de resultados e reprocessamento explícito. Correções no pacote R evitam colisão de cache de áudio e loop de aliases acima de 40 participantes.
- Prompts próprios, modelos iniciais para uso pessoal/profissional, versões imutáveis, duplicação, arquivamento e prompts de imagem. As análises fixam snapshot, prompt, configuração e runtime.
- Análises por período e em partes, com referências verificáveis. Síntese opcional em árvore combina partes sem truncar entradas silenciosamente. Resultados parciais permanecem identificados quando há falha posterior.
- Cotações, confirmação do teto, reserva de créditos, liquidação idempotente e histórico. Consumo em créditos é separado de custos/tokens do provedor, que ficam desconhecidos quando não há medição normalizada.
- Checkout e portal Stripe, webhooks assinados persistidos, reconciliação e crédito de fatura uma única vez. Valores de planos são exemplos de homologação e ficam indisponíveis sem configuração Stripe.
- Contas com o papel de administrador da plataforma podem gerenciar usuários, perfis de modelos, preços Stripe, trabalhos em revisão e releases das bibliotecas. Build usa apenas checkouts confiáveis configurados pelo operador; promoção e rollback preservam runtimes fixados por jobs anteriores.
- Exclusão registrada em diário externo ao banco, remoção de originais/derivados, backup offline com hashes, restauração em banco vazio e reaplicação das exclusões.

## Persistência e isolamento

PostgreSQL controla claims, capacidade, leases, reservas e publicação. Há uma execução por workspace e duas globais. Tentativas possuem fencing e diretórios próprios; uma tentativa antiga não publica snapshots nem débitos. O R tem limites de tempo, memória, arquivos e descritores, e é encerrado quando o supervisor morre.

Checkpoints completos são validados e reaproveitados. Uma chamada paga iniciada sem resultado confirmado entra em `needs_review`, mantendo a reserva, sem repetição automática. Processamento parcial de mídia preserva checkpoints privados e o snapshot anterior; análises já concluídas podem ser publicadas como parciais.

Escopo de workspace é conferido no backend. Há testes de acesso cruzado, viewer, CSRF, acesso por papel administrativo, ZIP inseguro, idempotência e concorrência de saldo. O ambiente usa apenas `CHATLENS_DATABASE_URL` e portas próprias: PostgreSQL 55439, API 8094, frontend 5187.

## Conta e segurança em 16/12/2026

O login usa e-mail e senha para todas as contas. A migração 0004 remove os campos do autenticador e limpa os dados de configuração nas sessões existentes, preservando o login. O painel usa o papel de administrador da plataforma. As ações de confirmação do e-mail pelo administrador, encerramento das outras sessões e exclusão da conta pedem a senha atual.

Na revisão, passaram 41 testes da API e seis testes de navegador. A tela de configurações foi conferida de 320 a 1.440 px. Os testes de navegador verificam o espaçamento dos quatro botões de **Seus dados e acessos** e a ausência de rolagem horizontal.

## Evidências de validação da entrega inicial

- **R: 334 verificações aprovadas**, sem falhas. O teste de build de runtime também executou `R CMD check` sobre o pacote construído.
- **Python/PostgreSQL: 30 testes aprovados** na rodada final (87,20 s). Incluem parser e adaptador R reais, provedores sintéticos, mídia, pseudônimos após novo processamento, síntese, resultados parciais, contrato HTTP, segurança, billing, exclusão e releases.
- Recuperação foi exercitada com **SIGKILL real do supervisor**, verificação do término do filho R e novo worker concluindo a importação, sem duplicar snapshot. Foram testados reaproveitamento de checkpoints, fencing, concorrência entre workspaces, teto global e reservas concorrentes.
- Stripe foi testado com assinatura HMAC real de segredo sintético e respostas externas controladas: entrega durável, duplicação, reconciliação, crédito por fatura e reutilização da chave após perda de resposta do checkout.
- **Browser: quatro testes desktop/celular**, com cadastro, verificação local, upload, importação real, análise, citações, consumo, contatos, versões de prompts, troca de espaços, administração, páginas públicas e verificações de acessibilidade WCAG com axe. Screenshots de dashboard, timeline, administração e login foram revisados visualmente.
- TypeScript e build Vite aprovados, rotas carregadas sob demanda. Bundle inicial de JavaScript de aproximadamente 235 kB (74 kB gzip). Ruff, formatação Python/Prettier e verificação de diff integram a revisão final.
- Backup real criado em `/tmp/chatlens-backup-readiness-20261002`. Restauração conferida em bancos dedicados, incluindo `chatlens_restore_20261002_v2`: 5 usuários sintéticos, 20 mensagens e 5 snapshots, com a migração da carteira aplicada após restaurar um backup anterior.
- Templates systemd passaram em `systemd-analyze --user verify`. Não houve instalação/ativação de serviços de produção, publicação, commit/push ou deploy remoto.

Os testes Python usam banco e storage de teste; os do navegador usam contas sintéticas no banco local. As 13 contas criadas pelas rodadas do navegador foram excluídas ao concluir a revisão, sem administradores sintéticos restantes. Respostas de IA em modo fixture são explicitamente marcadas e não servem para tirar conclusões sobre conversas reais. O frontend compilado e seus três assets iniciais também foram acessados pela API, com health informando banco, runtime e worker disponíveis.

## Limites para a primeira homologação

O projeto está preparado para testes locais, sem afirmar ausência absoluta de bugs ou certificação de produção. Chamadas pagas de IA, checkout externo Stripe, entrega SMTP e domínio/TLS precisam ser homologados com as credenciais e infraestrutura do operador. Nenhuma chamada paga foi feita durante o desenvolvimento.

Ainda não há MCP público, fusão incremental de exportações, importação iOS garantida, sentimento diário ou inferência de emoção vocal. O limite por workspace mede ZIPs originais; versões derivadas exigem monitoramento do volume. Backups usam os mesmos caminhos absolutos do ambiente original e precisam de retenção/criptografia na infraestrutura. Uma instalação distribuída com S3 não foi implementada.

Instruções completas, comandos e roteiro de homologação estão em [saas/README.md](../../saas/README.md). Para começar: `./run-app.sh --fixture` (abre `http://127.0.0.1:5187` no Chromium).

## Incidente de configuração corrigido

Correção após a primeira tentativa de uso: os testes de cadastro haviam consumido o limite compartilhado de localhost, mesmo após excluir as contas sintéticas. O contador local foi liberado; cadastros em desenvolvimento/fixture/loopback agora usam uma janela independente de 100 tentativas por minuto. O limite normal de 8 por hora foi mantido. A resposta 429 passou a informar o tempo restante real em vez da duração integral da janela. Testes de regressão cobrem isolamento de modos, IPv4/IPv6, acesso remoto, proxy, expiração e `Retry-After`. A suíte de segurança passou em 17 testes; cadastro e acesso autenticado pela aplicação em execução retornaram HTTP 200, com exclusão da conta temporária em seguida. Apenas a API foi reiniciada; os workers foram preservados.

A primeira migração herdou `DATABASE_URL` de outro projeto. As 36 tabelas criadas por essa execução foram identificadas pelas migrações de 02/10/2026 16:00:43–44, estavam sem dados de usuários, foram copiadas para `/tmp/chatlens-accidental-tables-backup.sql` e removidas com `DROP TABLE ... RESTRICT`. As 18 tabelas anteriores foram preservadas. A aplicação passou a usar exclusivamente `CHATLENS_DATABASE_URL`, com teste de regressão e launcher restrito ao banco local dedicado.
