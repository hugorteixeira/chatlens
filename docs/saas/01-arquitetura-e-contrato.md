# Proposta de SaaS para Chatlens

Esta proposta transforma o fluxo local da `chatlens` em um produto com contas, histórico de importações, análises reutilizáveis e cobrança. A recomendação é manter a biblioteca como motor de processamento em R e construir o produto ao redor dela. Este documento é uma proposta de arquitetura e contrato inicial; nenhuma API ou interface descrita aqui já foi implementada.

A revisão considerou os 11 arquivos de `R/`, as oito funções exportadas, documentação, estrutura dos testes e contratos relevantes do `genflow`. Referência: Chatlens 0.1.0, commit `50b7f091ac8724c863e8992773b37a65d9c8ae13`, em 2 de outubro de 2026. A suíte existente passou com 62 testes e 323 verificações, sem falhas, erros, avisos ou testes ignorados. Os testes usam respostas simuladas de provedores; isso não qualifica um serviço público nem mede a qualidade das análises.

Direção confirmada pelo proprietário: uso pessoal e profissional têm a mesma prioridade. A recomendação técnica desta revisão é Python na camada de aplicação e R nos workers; a escolha da arquitetura foi delegada à revisão.

## Produto e público inicial

A principal utilidade seria manter conversas organizadas ao longo do tempo, transformar mídias em material pesquisável e aplicar diferentes perguntas ao mesmo acervo. A pessoa importa o arquivo, entende o que foi recebido, escolhe o que processar, acompanha o trabalho e consulta resultados com evidências. Depois pode adicionar outra exportação ou trocar o prompt sem perder o histórico.

Os modelos profissionais podem abordar dúvidas recorrentes de clientes, compromissos assumidos, pedidos sem resposta, objeções e mudanças de assunto. Os pessoais podem abordar temas recorrentes, iniciativa nas conversas, desacordos e tentativas de reparação. As duas coleções fazem parte do lançamento. O onboarding permite escolher pessoal, profissional ou ambos e mudar depois, sem criar produtos ou motores separados. Os resultados precisam mostrar exemplos, contexto e limitações do recorte.

Não há evidência nesta revisão para afirmar demanda comercial. A hipótese a testar é que as pessoas valorizam organização contínua, reutilização das mídias já processadas e comparação entre períodos. Um piloto pequeno, com participantes dos dois públicos, deve medir retorno para uma segunda importação, uso de mais de um prompt, utilidade das evidências, disposição para pagar e custo real por usuário ativo. Importar uma vez por curiosidade pode favorecer pacotes avulsos; uso recorrente pode sustentar assinatura.

Um modelo melhor pode ser incorporado pelo Chatlens ou usado externamente via MCP. Isso torna o avanço dos modelos compatível com o produto. O trabalho específico do Chatlens continua sendo preparar, organizar, preservar e disponibilizar os dados e seus resultados.

## O que a biblioteca já oferece

| Área | Comportamento atual | Consequência para o SaaS |
| --- | --- | --- |
| Importação | `cl_whatsapp_import()` recebe ZIP de exportação Android, interpreta datas e mensagens multilinha e resolve anexos | Aproveitar o parser; validar uploads antes da chamada; não anunciar suporte a iOS sem implementá-lo e testá-lo |
| Estrutura | `chatlens_chat` é um data frame com atributos de origem e colunas de mensagens, anexos e enriquecimentos | Adaptador publica JSON normalizado; RDS fica como artefato interno confiável |
| Resumo | `cl_whatsapp_summary()` imprime e retorna invisivelmente contagens, períodos e notas de qualidade | É possível construir a prévia de importação sem extrair dados do console |
| Aliases | `cl_chat_anonymize()` substitui participantes e variantes nos textos existentes | Chamar de pseudonimização; nomes em mídias, telefones e outros identificadores exigem tratamento próprio |
| Áudio | `cl_chat_transcribe_audio()` converte mídia, chama `gen_stt()`, salva transcrições e checkpoint por item | Há reaproveitamento local; o cache de áudio precisa de correções antes de atender múltiplas importações |
| Imagens | `cl_chat_describe_images()` usa chamadas paralelas limitadas, versões, fingerprints, checkpoints e recuperação do índice | Reaproveitar as três políticas `missing`, `configuration` e `force`; controlar concorrência global no SaaS |
| Texto enriquecido | `cl_chat_process_media()` monta `text_enriched` com transcrições e descrições | Reexecutar após alterações das mídias e invalidar preparações dependentes |
| Preparação | `cl_prepare_analysis()` seleciona períodos e gera formatos `simple` ou `raw` | Aproveitar seleção temporal; acrescentar limite de contexto e referências a mensagens no adaptador |
| Análise | `cl_analyze_chat()` chama `gen_txt()` para cada entrada e grava prompt, resultado e metadados | API administra jobs, versões dos prompts, validação do resultado e consumo |
| Persistência local | RDS, TXT, JSON, manifests e checkpoints | Preservar como artefatos; banco transacional governa identidade, autorização, estado e cobrança |

Vídeos, documentos e contatos são reconhecidos como anexos, mas não existe fluxo público que interprete seu conteúdo. Não há análise diária de sentimento pronta, modelo de emoção vocal, biblioteca de prompts, fusão de exportações, busca de produto, API HTTP, contas, billing, MCP ou agendador persistente.

O formato `simple` economiza repetição de datas e remetentes, mas não limita tokens e não inclui identificadores estáveis de evidência. Dividir por mês também não garante que um mês caiba no contexto do modelo.

## Pontos que precisam de preparação

| Evidência no código | Efeito observado ou limite | Tratamento proposto |
| --- | --- | --- |
| [Identidade pelo nome do arquivo](../../R/utils.R#L49) e [gravação do importador](../../R/whatsapp_import.R#L113) | Duas exportações com o mesmo nome de TXT e mesmo cache podem substituir `chat_original.*` e `chat.*`; reproduzido com dois ZIPs sintéticos | IDs próprios da API, importações imutáveis e diretório independente por importação |
| [Fallback de transcrição por basename](../../R/media.R#L876) | Dois `AUDIO.mp3` diferentes produziram uma única chamada simulada e receberam a mesma transcrição | Cache de áudio por conteúdo, configuração efetiva e versão; conversões também precisam de identidade própria |
| [Reuso do TXT de áudio](../../R/media.R#L879) | Ao trocar o modelo, houve zero chamadas e o TXT antigo foi registrado com o modelo novo | Preservar proveniência real; não atribuir uma configuração nova a um resultado antigo |
| [Pool de aliases](../../R/anonymize.R#L27) | Existem 40 aliases; o laço de unicidade não termina com o 41º participante. Processo sintético interrompido por timeout | Gerar aliases sem limite fixo e permitir mapa explícito validado pela API |
| [Conversão de áudio](../../R/media.R#L8) | Comando de shell interpolado com nomes de arquivos; achado estático, sem executar entrada maliciosa | Invocação com argumentos seguros, nomes controlados, limites de processo e teste de nomes especiais |
| [Extração](../../R/whatsapp_import.R#L59) | O pacote não implementa sua própria política de tamanho expandido, quantidade de entradas ou caminhos permitidos | Validação e extração confinada; rejeitar traversal, links, bombas de descompressão e arquivos ambíguos |
| [Snapshot RDS e TXT](../../R/utils.R#L97) | São gravações separadas; não constituem transação com banco nem exclusão mútua entre jobs | Área privada de trabalho, publicação de artefatos completos e troca transacional do snapshot ativo |
| [Análise](../../R/analyze.R#L286) | Não há fila durável, orçamento de contexto ou retomada gerenciada; falha pode virar `analysis_text = NA` sem abortar todo o retorno | Subtarefas por período/bloco e prompt, estados explícitos e verificação do payload além do exit code |
| [Preparação](../../R/analyze.R#L206) | `input.txt` e `input.rds` usam localização fixa por período; uma nova preparação substitui a anterior | Guardar cópia imutável do input exato por execução, com hash e mapa de evidências |
| [Persistência do resultado de imagem](../../R/media.R#L1718) | Metadados finais guardam duração e classe da resposta, mas não um registro padronizado durável de tokens/custo por chamada | Acrescentar medição estruturada onde disponível; custo estimado ou desconhecido não pode aparecer como custo confirmado |
| [Pseudonimização](../../R/anonymize.R#L122) | Aliases ficam associados aos nomes originais; novos enriquecimentos podem reintroduzir nomes | Original restrito, visão derivada, revisão após enriquecimento e informação clara sobre envio das mídias |

Os testes existentes passam mesmo com os problemas reproduzidos acima. Eles cobrem muitos caminhos importantes, mas não esses cenários específicos. As reproduções adicionais usaram conteúdo artificial, diretórios temporários e provedores simulados.

O adaptador também deve controlar os defaults do `genflow`. No namespace instalado consultado, 0.0.8.9000, STT oferece `directory`, `checkpoint_dir`, `save_txt`, `resume` e `chunk_retry_forever`; a transcrição pode salvar em `~/.genflow/transcripts` quando não recebe diretório. `gen_txt.default()` tem `persist = TRUE`. Portanto, isolar somente `cache_dir` da Chatlens é insuficiente. Fixar diretórios privados, desativar persistência redundante quando possível e limitar tentativas. A assinatura efetivamente carregada deve ser validada a cada release.

## Componentes e responsabilidades

```mermaid
flowchart LR
    Web[Frontend React] --> API[chatlens_api]
    MCP[MCP autenticado] --> API
    API --> DB[(PostgreSQL)]
    API --> Files[(Armazenamento privado)]
    Jobs[Supervisor de jobs] --> DB
    Jobs --> R[Processos R isolados]
    R --> Lib[chatlens e genflow]
    R --> Files
    API --> Pay[Provedor de pagamento]
```

Recomendo `chatlens_api` em Python com Django e Django REST Framework: autenticação, sessões, migrações e base administrativa ajudam a reduzir trabalho de aplicação. A biblioteca permanece em R; o supervisor executa um entrypoint R fixo com especificação JSON validada. Essa escolha acrescenta Python ao stack, mas evita colocar toda a infraestrutura de contas e cobrança dentro de um pacote analítico. Django fornece autenticação e administração, porém autorização por workspace continua sendo responsabilidade do produto. [Autenticação do Django](https://docs.djangoproject.com/en/5.2/topics/auth/) e [admin do Django](https://docs.djangoproject.com/en/5.2/ref/contrib/admin/).

O frontend seria React com TypeScript e Vite, servido na mesma origem da API. Sessão em cookie seguro e proteção CSRF simplificam o acesso web. Autenticação remota para MCP terá um fluxo OAuth próprio e reaproveitará as mesmas regras de autorização. [Autenticação no DRF](https://www.django-rest-framework.org/api-guide/authentication/).

Começar com um monólito modular, PostgreSQL e um supervisor separado. A tabela de jobs pode ser a própria fila durável inicial, reivindicada por transações curtas com `FOR UPDATE SKIP LOCKED`. O supervisor renova leases enquanto o R trabalha. Isso exige implementar e testar recuperação, tentativas e concorrência; o comando SQL sozinho não oferece essas garantias. [Documentação do PostgreSQL](https://www.postgresql.org/docs/current/sql-select.html).

Para a primeira instalação, um volume persistente privado pode guardar os diretórios de trabalho e checkpoints, com backup fora do host. ZIPs e resultados publicados podem ir para armazenamento de objetos compatível com S3. Não chamar disco efêmero de persistência. O contrato deve permitir restaurar todos os artefatos e manter os caminhos esperados pelo RDS, por montagem estável ou remapeamento testado.

## Dados canônicos e múltiplas importações

| Entidade | Significado |
| --- | --- |
| `user` | Pessoa que autentica no produto |
| `workspace` e `membership` | Proprietário dos dados, configurações, limites e papéis; uma conta pessoal também ganha um workspace |
| `contact` | Cliente, amigo ou outro contato opcional do usuário; não é uma conta com acesso |
| `conversation` | Conversa lógica organizada pelo usuário; pode ter vários participantes e importações |
| `import` | Um ZIP recebido, seu hash, opções de parsing, origem, status e inventário |
| `snapshot` | Versão imutável do conjunto de mensagens e enriquecimentos usado numa análise |
| `message` e `attachment` | Dados normalizados com proveniência e identidade da API |
| `prompt` e `prompt_version` | Instrução reutilizável e versões imutáveis; separar prompt de imagem e prompt de análise |
| `analysis_run` e `analysis_item` | Uma solicitação e suas combinações de snapshot, prompt, período e bloco |
| `job` e `job_attempt` | Trabalho operacional persistente, lease, etapa, resultados e falhas |
| `artifact` | Arquivo privado com hash, tamanho, versão e proprietário |
| `usage_event`, `credit_reservation`, `ledger_entry` | Medição, reserva e movimentação de consumo auditável |
| `subscription`, `billing_event`, `runtime_release`, `audit_event` | Assinatura, conciliação financeira, releases e auditoria |

Todas as entidades de cliente têm escopo de workspace. A relação entre IDs também precisa ser validada: não basta que dois objetos existam. O backend resolve identidade e permissões; não aceita um `user_id`, papel ou plano enviado pelo navegador como autoridade. Papéis iniciais: `owner`, `member`, `viewer`. `platform_admin` é separado e não concede leitura irrestrita das conversas pela interface de suporte.

O primeiro MVP preserva cada importação e permite escolher explicitamente o snapshot analisado. Detecta ZIP idêntico dentro do mesmo workspace e apresenta o registro existente. Várias importações de uma conversa podem ter períodos sobrepostos; somar todas produz contagens e análises erradas.

Fusão incremental é uma fase posterior: detectar candidatos por remetente, data, texto, mídia e sequência, conservar ocorrências legítimas repetidas e permitir revisão de ambiguidades. Nome da conversa, nome do participante ou timestamp isolado não estabelece identidade. Sem identificador nativo de mensagem no TXT, não prometer deduplicação infalível. Até a fusão estar qualificada, cada análise usa um snapshot escolhido e não soma exportações sobrepostas.

## Retomada e controle de execução

Cada solicitação longa retorna `202` com IDs persistidos. As etapas são validação, importação, processamento das mídias selecionadas, preparação, análise e publicação. Um job não depende de uma aba aberta. Os estados canônicos são `queued`, `running`, `retry_wait`, `cancel_requested`, `cancelled`, `succeeded`, `partially_succeeded`, `failed` e `needs_review`.

O supervisor usa heartbeat, prazo de lease e token crescente de propriedade. Um worker que perdeu o lease não pode publicar resultado ou debitar consumo. Além da proteção no banco, tentativas concorrentes não compartilham arquivos mutáveis: cada tentativa tem sua área; só checkpoints completos e compatíveis são promovidos ou reutilizados. Antes de repetir um trabalho, encerrar ou isolar a tentativa anterior e reconciliar o que já foi salvo.

Se o servidor cair após 80 de 100 imagens, reutilizar as 80 com checkpoints válidos e processar as restantes. Isso vale quando os checkpoints sobrevivem. Se o provedor recebeu uma chamada e a resposta não foi persistida, o custo e o resultado podem ser incertos. Consultar o provedor quando houver recurso de reconciliação; de outro modo usar `needs_review` e uma política explícita de nova tentativa. Não prometer execução externa exatamente uma vez.

Separar idempotência do pedido HTTP, unicidade da publicação e unicidade do lançamento de consumo. Uma nova execução com `force` é diferente de retomar a mesma execução: retomada não deve repetir tudo só porque o pedido original era forçado.

Limitar jobs por workspace, processos R por host e chamadas por credencial/provedor. A combinação de jobs simultâneos e `workers` internos precisa respeitar o mesmo orçamento. Preservar falhas por item e permitir resultado parcial, com cobertura visível.

## Análises que as pessoas conseguem conferir

Guardar a versão do prompt, modelo, parâmetros efetivos, versão da biblioteca, input exato, hash do snapshot, itens de mídia usados e consumo. Cada afirmação relevante deve apontar para mensagens ou intervalos verificáveis. A preparação atual não fornece esse contrato: o adaptador precisa acrescentar referências estáveis e validar as citações retornadas.

Para acervos grandes, estimar contexto antes da execução, dividir em blocos com vizinhança suficiente e fazer síntese hierárquica quando necessário. Preservar o vínculo entre síntese e fontes. Informar cobertura, lacunas e mensagens excluídas; não cortar silenciosamente o começo do chat.

Prompts personalizados são texto, sem acesso a comandos ou ferramentas privilegiadas. Conteúdo importado é dado não confiável. Resultados e transcrições são conteúdo não confiável também; não podem instruir o backend a mudar permissões, enviar arquivos ou chamar URLs arbitrárias.

Métricas observáveis, como volume diário e distribuição por participante, são calculadas deterministicamente. Uma futura série de tom emocional deve mostrar exemplos, volume e cobertura, com opção de revisão. Ausência de mensagens é dado ausente. Não apresentar classificação emocional como diagnóstico, verdade sobre intenções ou uma nota universal do relacionamento.

O experimento de emoção vocal fica para depois. Primeiro definir a pergunta, obter exemplos revisados e avaliar o modelo no contexto real de uso. Preservar origem textual ou acústica do sinal; o usuário precisa saber quando o indicador veio da transcrição e quando veio do áudio.

## Configurações e administração da cobrança

Configurações do cliente: perfil, fuso, idioma, retenção, pseudônimos, preferências de processamento, modelos habilitados, orçamento e gestão de sessões. O backend valida tudo. Começar com credenciais dos provedores gerenciadas pela plataforma; BYOK pode ser adicionado depois com armazenamento protegido e isolamento por processo.

Cobrança sugerida: assinatura com franquia e limite de armazenamento, mais recargas opcionais. Um pacote avulso pode atender o uso pessoal esporádico. Valores dependem do piloto. Minutos de áudio, imagens e tokens possuem custos diferentes; mostrar unidades compreensíveis e registrar a tabela de conversão usada quando houver créditos.

Antes de executar, apresentar estimativa e teto autorizado; reservar saldo transacionalmente; depois reconciliar o consumo medido. Distinguir custo estimado, medido e desconhecido. Não cobrar novamente uma chamada reutilizada do cache ou um lançamento repetido pelo sistema. Encerrar assinatura não deve apagar os dados imediatamente.

Checkout e portal de cobrança podem ser hospedados pelo provedor, com Stripe como implementação inicial sugerida. A API valida assinatura de webhooks, guarda eventos e reconcilia estados, pois entregas podem se repetir e chegar fora de ordem. Redirecionamento de pagamento não é confirmação de assinatura ativa. [Webhooks da Stripe](https://docs.stripe.com/webhooks).

O admin precisa de clientes/contas, configurações globais, planos, consumo, jobs, falhas, armazenamento, auditoria, catálogo de modelos e releases. Conteúdo privado fica fora das listagens operacionais; acesso de suporte, quando existir, deve ser concedido com escopo e prazo.

“Atualizar bibliotecas” significa selecionar uma release conhecida de `chatlens` e `genflow`, construir/testar em ambiente separado, verificar o namespace em processo novo, promover workers gradualmente e permitir rollback compatível. Registrar versões desejadas e realmente carregadas. Não instalar pacotes em um processo R atendendo trabalho. A API registra a solicitação de promoção; um executor de deploy com permissões limitadas aplica a release aprovada.

## MCP como acesso adicional

Começar com ferramentas de leitura: `list_conversations`, `search_messages`, `get_message_context`, `get_analysis` e `get_timeline`. Elas usam os mesmos serviços e filtros de acesso da API, com paginação e limite de conteúdo. Disponibilizar também `search` e `fetch` quando exigidos pela experiência de integração escolhida.

ChatGPT documenta conexão a servidores MCP remotos com autenticação; Claude também oferece conectores remotos. Disponibilidade, publicação em diretório e permissões de organizações devem ser verificadas no cliente escolhido durante a implementação. [ChatGPT Developer mode](https://developers.openai.com/api/docs/guides/developer-mode) e [conectores remotos do Claude](https://support.claude.com/en/articles/11175166-get-started-with-custom-connectors-using-remote-mcp).

Usar HTTPS, OAuth, escopos e seleção das conversas autorizadas; revogação deve cortar novos acessos. Validar tokens destinados ao servidor MCP e não repassar tokens de terceiros como identidade interna. [Autorização do MCP](https://modelcontextprotocol.io/specification/2025-11-25/basic/authorization).

MCP entrega dados ao modelo escolhido no aplicativo externo. Não transforma uma assinatura de ChatGPT/Claude em crédito da API do Chatlens, não escolhe automaticamente um modelo mais forte e não remove limites de contexto. Caso uma futura ferramenta execute análise no backend, ela gera um job e segue o mesmo orçamento e autorização do SaaS.

## Contrato inicial entre API e frontend

O backend publicará OpenAPI versionado em `/api/v1/openapi.json`. Até lá, esta tabela é a proposta compartilhada. Após implementação, o OpenAPI testado será a referência executável; frontend e fixtures devem ser gerados ou validados contra ele.

| Família | Operações mínimas propostas |
| --- | --- |
| Identidade | `/api/v1/auth/*`, `GET /api/v1/me` |
| Workspace | `/api/v1/workspaces`, `/workspaces/{workspace_id}/settings`, `/workspaces/{workspace_id}/members` |
| Contatos e conversas | `/api/v1/contacts`, `/api/v1/conversations`, `/conversations/{id}/imports`, `/conversations/{id}/snapshots` |
| Uploads | `POST /api/v1/uploads`, `POST /uploads/{id}/complete`, `POST /api/v1/imports`, `GET /imports/{id}` |
| Mensagens e mídia | `GET /api/v1/messages`, `GET /messages/{id}/context`, `GET /api/v1/attachments`, `POST /api/v1/processing-quotes`, `POST /api/v1/processing-runs` |
| Prompts | `/api/v1/prompts`, `/prompts/{id}/versions` |
| Análise | `POST /api/v1/analysis-quotes`, `POST /api/v1/analysis-runs`, `GET /analysis-runs/{id}` |
| Trabalhos | `GET /api/v1/jobs`, `GET /jobs/{id}`, `POST /jobs/{id}/cancel`, `POST /jobs/{id}/retry` |
| Resultados | `GET /api/v1/analyses`, `GET /analyses/{id}`, `GET /api/v1/timeline`, `POST /api/v1/exports`, download autorizado de artefatos |
| Consumo | `GET /api/v1/billing/summary`, `GET /billing/usage`, `POST /billing/checkout`, `POST /billing/portal`, webhook separado |
| Produto | `GET /api/v1/capabilities`, exportação e exclusão de dados, sessões e concessões MCP |
| Administração | `/api/v1/admin/accounts`, `/admin/jobs`, `/admin/providers`, `/admin/plans`, `/admin/audit-events`, `/admin/runtime-releases`, `/admin/deployments` |

Paths abreviados herdam `/api/v1`. Listagens levam `workspace_id` e filtros documentados; isso seleciona escopo, mas nunca substitui autorização. Identificadores públicos são opacos. Contatos e listagens de snapshots só usam dados autorizados. Busca e timeline indicam qual snapshot foi consultado.

Datas trafegam em ISO 8601; a origem guarda fuso e opções de parsing. Dinheiro usa unidade mínima inteira e moeda. Listagens são paginadas com cursor. Erros usam `{error: {code, message, details, request_id}}`, sem paths internos ou segredos. `GET /me` fornece identidade, workspaces, papéis e permissões calculadas; `/capabilities` fornece funcionalidades e modelos disponíveis, com razão para indisponibilidade.

Operações com efeitos repetíveis ou custo usam `Idempotency-Key`, vinculada ao ator, workspace, operação e hash do payload. Mesma chave e payload retorna o mesmo recurso; payload diferente resulta em conflito. Estados e progresso vêm do servidor. Polling com backoff atende o MVP; SSE pode ser acrescentado sem mudar o estado canônico.

Exemplo de solicitação de análise:

```json
{
  "workspace_id": "ws_example",
  "conversation_id": "conv_example",
  "snapshot_id": "snap_example",
  "prompt_version_ids": ["pv_example_a", "pv_example_b"],
  "period": "month",
  "select": ["2026-08", "2026-09"],
  "formatting": "simple",
  "model_profile_id": "balanced",
  "quote_id": "quote_example"
}
```

A cotação já vincula opções, snapshot, versões, orçamento e validade. Mudanças exigem cotação nova. Dados de cartões, senhas, credenciais de modelo e regras de preço não passam a ser responsabilidade do frontend.

## Ordem de construção

1. Corrigir e testar os bloqueios do motor; fechar contrato da API; construir autenticação, isolamento, upload, importações imutáveis e recuperação após interrupção.
2. Entregar processamento de mídias, biblioteca de prompts, múltiplas análises, leitor com evidências e consumo medido. Executar o piloto com dados autorizados.
3. Completar billing, administração, promoção de releases, backups e teste de restauração antes de abrir uma versão paga.
4. Acrescentar fusão incremental, comparação entre snapshots, MCP de leitura e colaboração conforme o uso justificar.
5. Avaliar sentimento contextual e sinais acústicos com conjuntos de avaliação e apresentação explícita da incerteza.

A versão comercial inicial inclui os itens 1 a 3. Funcionalidades posteriores precisam aparecer como indisponíveis ou ficar fora da navegação até serem implementadas. Os prompts seguintes detalham o backend e o frontend dessa versão.
