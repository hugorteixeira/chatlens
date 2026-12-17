# Prompt para construir chatlens_api

Desenvolva `chatlens_api`, o backend de um SaaS para organizar e analisar exportações de conversas do WhatsApp. Use a biblioteca R `chatlens` como motor de importação, enriquecimento de mídia e análise por LLM. O produto atende uso pessoal e profissional com a mesma prioridade: clientes, amigos, parceiros e família. A pessoa deve importar diversas conversas e exportações, executar múltiplos prompts prontos ou personalizados, consultar histórico e evidências e controlar seus gastos.

Entregue software funcional, migrações, contratos, testes e instruções operacionais. Trabalhe em etapas verificáveis e avance até concluir o escopo da versão comercial definido aqui. Diferencie recursos implementados, simulados para desenvolvimento e adiados. Não apresente um scaffold ou uma documentação de intenção como sistema concluído.

Leia o repositório real da Chatlens, seu `AGENTS.md`, README, `DESCRIPTION`, `NAMESPACE`, fontes e testes. O checkout de referência está em `/home/hugorteixeira/Documents/Libs/pessoal/chatlens`; se o ambiente for outro, localize a fonte fornecida. Leia também `01-arquitetura-e-contrato.md`, se anexado. Confirme contratos contra o código atual: a descrição abaixo é uma referência, não autorização para inventar funções da biblioteca.

## Arquitetura escolhida

Use Python, Django e Django REST Framework para a API, PostgreSQL para dados e jobs, e processos R separados para o processamento. Organize um monólito modular com supervisor de jobs executado separadamente. Frontend React/TypeScript será outro consumidor de `/api/v1`. Sirva frontend e API sob a mesma origem para usar sessões seguras com CSRF. Declare e fixe versões suportadas de todas as dependências.

Comece com fila durável no PostgreSQL, reivindicação transacional de jobs, leases e heartbeat. O supervisor pode ser um management command do mesmo projeto; ele executa o R fora do processo HTTP. Justifique qualquer necessidade de acrescentar broker ou orquestrador. Evite criar infraestrutura distribuída sem uma necessidade demonstrada.

Use armazenamento privado em diretório persistente. Checkpoints que permitem retomada precisam sobreviver a reinícios. Forneça scripts locais para Linux, ambiente virtual Python, biblioteca R isolada, variáveis documentadas, migrações e procedimento de backup/restauração. Não use Docker ou Compose: o usuário definiu explicitamente essa preferência durante a implementação. Em produção, trate segredos e permissões de infraestrutura separadamente do código da aplicação.

Organize módulos de identidade, workspaces, conversas/importações, mídias, prompts/análises, jobs, consumo/billing, administração e artefatos. Separe serviços de domínio dos handlers HTTP para reutilização futura em MCP.

## Contrato real do motor R

As funções públicas disponíveis são:

```r
chat <- cl_whatsapp_import(path, cache_dir = cache, chat_key = import_key,
                           ask_confirmation = FALSE, tz = tz,
                           date_order = date_order, workers = parser_workers)
summary <- cl_whatsapp_summary(chat)
chat <- cl_chat_anonymize(chat, alias_map = aliases, interactive = FALSE,
                         cache_dir = cache)
chat <- cl_chat_transcribe_audio(chat, cache_dir = cache, ...)
chat <- cl_chat_describe_images(chat, cache_dir = cache, ...)
chat <- cl_chat_process_media(chat, cache_dir = cache)
prepared <- cl_prepare_analysis(chat, period = period, select = select,
                                formatting = formatting, cache_dir = cache)
analysis <- cl_analyze_chat(prepared, prompt = prompt, ...)
```

Esse trecho exemplifica chamadas, não fixa a ordem de tratamento de dados pessoais. Defina uma visão original restrita e uma visão derivada para análise. Pseudonimizar antes das mídias não remove nomes que a transcrição ou descrição produzir depois; reaplique a política na visão de texto enriquecido antes da análise. Informar e autorizar o envio de áudio/imagem ao provedor é um passo distinto.

`chatlens_chat` é um data frame com atributos, não uma entidade HTTP. `cl_whatsapp_summary()` retorna uma lista invisivelmente. `period` aceita `all`, `year`, `month`, `week`, `day`; `formatting` aceita `simple` e `raw`. Imagens têm `missing`, `configuration`, `force`; áudio não tem a mesma API de versionamento. Funções podem devolver objetos com falhas por item; exit code zero não prova sucesso integral.

As funções usam arquivos locais e paths nos objetos RDS. Passe `cache_dir` explicitamente e atribua `chat_key` opaco gerado pelo servidor. Nunca use nome de arquivo como identidade do cliente ou diretório global compartilhado. Não aceite RDS, caminhos locais, código R, executáveis ou argumentos arbitrários enviados pelo usuário.

Construa um entrypoint R fixo, chamado por argumentos de processo seguros, recebendo uma especificação JSON validada. Ele devolve resultados JSON e manifesto de artefatos com esquema versionado. O supervisor e o R têm apenas os segredos e acessos necessários à tarefa. Não interpolar prompt ou caminho em comandos shell ou `Rscript -e`.

A API gerencia configurações efetivas de modelo e provedor. Use allowlist de parâmetros; `...` do R não vira passthrough HTTP. Desabilite ferramentas/plugins de LLM nos fluxos de análise inicial. Valide capacidades no namespace carregado, especialmente `genflow` e batches de imagem, antes de ler ou escrever cache de imagem. Não instalar ou descarregar namespaces durante jobs.

Audite os efeitos do `genflow`: transcrição pode salvar em seu próprio diretório; texto pode ter `persist = TRUE`; retries de chunks podem ser ilimitados por default. Configure `directory`, `checkpoint_dir`, persistência e limites explicitamente quando suportados. Chamadas de texto devem usar `persist = FALSE` quando a Chatlens já for responsável pelos artefatos. Os processos não devem herdar credenciais ou configurações pessoais do host.

## Correções necessárias antes do uso público

Valide e resolva os seguintes casos com reproduções pequenas e testes de regressão. Prefira correções do motor na própria biblioteca, mantendo a API pública pequena e alinhando README, roxygen, man e testes. Não copie o parser inteiro para Python.

1. Em `R/media.R`, transcrições e conversões de áudio usam basename. Dois áudios diferentes com o mesmo nome podem compartilhar o resultado. Corrigir identidade dos artefatos e preservar proveniência por conteúdo, configuração e versão.
2. O fallback de TXT de áudio pode reutilizar transcrição antiga após troca de modelo e registrá-la como se tivesse sido gerada pela nova configuração. Não relabelar resultados históricos.
3. Em `R/anonymize.R`, a geração automática tem 40 aliases e pode não terminar com mais participantes. Tornar a geração ilimitada e validar aliases e variantes explícitos.
4. A conversão FFmpeg monta comando shell com paths. Tornar a chamada segura para arquivos não confiáveis, com timeout e limites de recursos.
5. `chat.rds` e `chat.txt` são escritos separadamente; `input.*` é substituído por período. A publicação no SaaS exige artefatos completos e imutáveis por snapshot/run, sem supor transação no filesystem do pacote.

O adaptador pode resolver isolamento e publicação sem alterar o contrato local da biblioteca. Acrescente instrumentação estruturada mínima quando necessária para progresso, status e uso: não trate mensagens de console como contrato estável. O fluxo atual de imagens não conserva tokens/custo por chamada em formato padronizado no artefato final; registrar o uso antes de remover checkpoints quando ele estiver disponível. Quando não estiver, marcar estimado/desconhecido, sem inventar valores medidos. Qualquer integração que use helpers privados deve ficar confinada, versionada e coberta por testes de contrato; priorize funções públicas. Não reintroduzir APIs removidas de períodos/exportação. Todos os testes novos usam diretórios temporários, inclusive testes de defaults; não ler conversas pessoais nem chamar provedores pagos na suíte automatizada.

## Identidade e dados canônicos

Implemente cadastro, verificação de e-mail, login, logout, recuperação de senha, revogação de sessões e desativação de conta usando mecanismos maduros do framework ou integração de identidade documentada. Use e-mail e senha para todas as contas, com cookie HttpOnly/Secure em produção, CSRF inclusive no login e limitação de tentativas. Libere o painel administrativo pelo papel de administrador da plataforma. Não implementar criptografia ou recuperação de senha caseira.

Crie um workspace automaticamente no cadastro. Usuário, workspace, assinatura e contato analisado são entidades distintas. Uma pessoa pode usar o mesmo produto para conversas pessoais e profissionais; coleções/etiquetas e workspaces adicionais permitem separação. O onboarding oferece pessoal, profissional ou ambos, sem restringir recursos fundamentais por essa escolha.

Papéis: `owner`, `member`, `viewer`; administrador da plataforma é um papel separado. A API calcula permissões a partir da sessão/token e memberships atuais. Nunca confiar em `user_id`, `workspace_id`, plano ou papel enviados pelo cliente sem validar propriedade e vínculo. Recursos aninhados e tarefas de workers obedecem à mesma regra.

Projete tabelas para usuários, workspaces/memberships/configurações, contatos opcionais, conversas/participantes, uploads/importações, snapshots/mensagens/anexos, versões de enriquecimentos, prompts/versões, análises/itens, jobs/tentativas, artefatos, reservas/ledger/uso, assinaturas/eventos de billing, auditoria e releases/deployments. Use constraints, índices e chaves relacionais que impeçam relações entre workspaces diferentes. Dados de domínio pertencem ao workspace; os registros globais de configuração são explicitamente separados.

PostgreSQL guarda o estado canônico da aplicação; ZIPs, RDS, TXT e JSON são artefatos privados associados a registros. Não inferir permissão por nome de diretório. Aplique filtros de autorização centralizados e defesa adicional por RLS onde viável, com papel de runtime sem bypass e contexto transacional limpo no pool. Demonstre isolamento por testes, incluindo SQL, buscas, downloads e jobs.

## Upload e histórico de conversas

Suporte upload de vários ZIPs com estados independentes, tamanho e hash verificados, criação/finalização idempotente e inventário antes de chamadas pagas. Mostrar período, participantes, contagens, mídias ausentes e opções de fuso/data. `omit_sender_na` deve ser uma política explícita; conservar eventos de sistema na origem e permitir excluí-los da análise.

Valide entradas ZIP: caminhos absolutos ou que escapem da raiz, links, nomes especiais, entradas duplicadas, quantidade de arquivos, tamanho total descomprimido e limites de CPU/memória/tempo. O Content-Type declarado não basta. Processar em ambiente confinado; arquivos nunca ficam públicos por estarem no storage. Não executar conteúdo enviado.

Suporte Android conforme o parser real. Se houver mais de um TXT candidato plausível, sinalize ambiguidade para resolução; não selecione silenciosamente uma conversa por nome. Não anunciar iOS, documentos ou vídeos como analisáveis sem implementação e testes correspondentes.

Uma conversa lógica tem várias importações imutáveis. Um ZIP idêntico no mesmo workspace pode apontar ao registro existente; hashes e dedupe não atravessam clientes. Cada mensagem da API tem identidade estável dentro da origem e referência à ocorrência importada; `message_id` sequencial da lib sozinho não serve como identidade global.

No MVP, a análise usa um snapshot escolhido explicitamente. Preserve versões e permita comparar resultados de snapshots selecionados. Não somar exportações sobrepostas. Fusão incremental posterior requer alinhamento de sequência, proveniência, tratamento de repetições legítimas e revisão de ambiguidades; não use apenas `distinct(timestamp, sender, text)`.

## Execução durável e recuperação

Persistir job e sua especificação antes de responder `202`. Implementar etapas com checkpoints: validar, importar, processar áudio/imagens selecionados, gerar texto derivado, preparar, analisar e publicar. Não depender de memória do servidor HTTP ou do navegador.

Estados públicos exatos: `queued`, `running`, `retry_wait`, `cancel_requested`, `cancelled`, `succeeded`, `partially_succeeded`, `failed`, `needs_review`. Documente transições legais, estados terminais, motivos e ações permitidas. Progresso tem etapa, contagens concluídas/reutilizadas/ausentes/falhas, total conhecido ou nulo e horário da última atualização. ETA é estimativa.

Reivindique jobs em transações curtas com lease, heartbeat, contador de tentativas e token crescente de propriedade. Nenhuma transação de banco deve ficar aberta esperando a LLM. O supervisor mantém heartbeat enquanto o R executa. Reaper recupera leases vencidos; SIGTERM solicita parada controlada e checkpoints.

Uma tentativa sem lease não publica estado nem consumo. Fencing no banco não impede um R antigo de escrever arquivos: use diretórios privados por tentativa e publicação por manifesto validado. Reutilize apenas checkpoints completos, compatíveis e originados de tentativas encerradas ou isoladas. Preservar caminhos dos RDS com montagem estável ou remapeamento específico testado.

Uploads de artefatos e transações de banco não são atômicos em conjunto. Grave objetos imutáveis, valide integridade, depois confirme referências e conclusão por transação condicionada ao lease. Limpe órfãos posteriormente sem apagar artefatos referenciados. Retomada verifica os hashes e os resultados existentes antes de reenviar trabalho.

Use retries limitados com backoff/jitter para falhas transitórias, respeitando rate limits. Erros de credenciais/configuração aguardam correção. Um timeout pode deixar resultado externo desconhecido: recuperar por request ID quando suportado; senão registrar `needs_review` conforme a política de custo. Não garantir exatamente uma chamada externa por item. Nunca duplicar a publicação ou o débito interno da mesma operação.

Uma execução `force` cria versões novas, mas a retomada dessa mesma execução reaproveita seus itens já concluídos. Não reinvocar `force` para o chat inteiro a cada retry. Resultados parciais não se tornam sucesso total; falha nova também não apaga versão válida anterior.

Limitar globalmente jobs/processos/chamadas por workspace e por credencial de provedor. Coordenar `workers` internos da biblioteca com esses limites. Cancelar pede interrupção, preserva resultados e reconcilia custos já incorridos; não afirmar cancelamento antes de ele ser efetivo.

## Prompts e qualidade das análises

Entregue biblioteca de prompts com duas coleções de igual destaque, pessoal e profissional, e prompts privados personalizados. CRUD, duplicação, arquivamento e versões imutáveis. Prompt de imagem e prompt de análise são tipos distintos. Cada execução fixa versão do prompt, configurações efetivas, snapshot, mídia selecionada e runtime release.

Permita aplicar vários prompts a um snapshot e período; cada combinação é item retomável. Alterar um prompt não modifica análises anteriores. Texto personalizado não permite código, ferramentas externas ou URLs privilegiadas.

Catálogo de modelos expõe modalidades e parâmetros realmente suportados pelo runtime. Sem nomes de modelos obsoletos fixos no frontend. Escolhas devem ser perfis configuráveis, com provedor/modelo/versionamento registrados no resultado.

Antes de chamar a LLM, estime contexto com o tokenizer apropriado quando disponível, reserve espaço para resposta e divida entradas grandes de forma explícita. Use recorte temporal e síntese hierárquica quando necessário. Não truncar mensagens silenciosamente. Persistir cobertura, exclusões, falhas, ordem dos blocos e mapa de proveniência.

Crie mapa entre referências presentes no input e IDs de mensagens. O formato `simple` atual não faz isso sozinho. Pode-se produzir uma coluna textual derivada e passá-la por `text_col` a `cl_prepare_analysis()`, preservando o comportamento do pacote. Grave o input exato efetivamente enviado, inclusive instruções, e valide IDs/citações devolvidos. Referências inventadas devem ser marcadas inválidas ou impedir publicação como resultado verificado.

Resultado estruturado contém observações, hipóteses, evidências, cobertura, limitações e sugestões. Mantenha também a resposta textual original. Observações quantitativas são calculadas pelo código; inferências da LLM são identificadas como interpretações. Não usar scores clínicos, rótulos de personalidade ou certeza sobre intenções. Sentimento diário e emoção vocal ficam fora do MVP; preparar extensibilidade sem simular esses recursos.

Busca inicial pode usar PostgreSQL e filtros temporais; embeddings só entram com benefício demonstrado. Qualquer índice futuro deve respeitar escopo, retenção e exclusão. Não atribuir ao modelo acesso a um histórico maior que o realmente consultado.

## Configurações e proteção dos dados

Configurações: idioma, fuso, finalidade de uso, retenção, aliases, opções de mídias, perfis de modelo e teto de gasto. Aplicar schema e versionamento, com trilha de alteração. Defaults seguros e custo visível antes de processar.

Criptografia em trânsito e no storage, segredos fora de logs, URLs de download curtas e autorizadas, logs operacionais sem texto integral de chats, mascaramento de erros de provedor. Configurações de LLM pertencem ao servidor; credenciais nunca retornam para navegador ou MCP.

Explicar o que será enviado a cada provedor e registrar a escolha do usuário. Pseudonimização não garante anonimização de imagens, voz, conteúdo ou mapas de aliases. Não afirmar criptografia ponta a ponta se o servidor/provedor precisa acessar os dados em claro.

Implementar exportação e exclusão por conversa e conta, abrangendo originais, derivados, índices, manifests e arquivos do `genflow`. Cancelar jobs associados e impedir que um worker tardio republique dados excluídos. Retenção de backups deve ser documentada e respeitada na restauração por meio de tombstones/exclusões reaplicadas. Registros financeiros estritamente necessários são tratados separadamente do conteúdo das conversas.

## Billing e consumo

Criar planos, franquias, armazenamento, saldo, histórico e portal de cobrança. Implementação inicial sugerida: Stripe em modo de teste, checkout e portal hospedados; segredos reais ficam na configuração. Preços e moeda são parâmetros, não números inventados para produção.

Medir unidades originais: áudio, imagens, tokens e armazenamento. Se usar créditos, registrar a regra de conversão e sua versão. Mostrar estimativa, reserva, consumo confirmado e valores desconhecidos separadamente. Custo do provedor e preço cobrado ao cliente são campos diferentes.

`processing-quotes` e `analysis-quotes` fixam escopo, opções, preço/regra, validade e teto. Reservar saldo e cota atomicamente para impedir que dois jobs gastem o mesmo saldo. Cada item tem chave única de lançamento; liquidar ou liberar a reserva ao concluir/cancelar/falhar. Um resultado incerto não pode ser cobrado duas vezes. Cache reutilizado não gera nova cobrança de inferência; armazenamento/assinatura seguem suas regras próprias.

Validar assinatura dos webhooks, persistir recebimento duravelmente, deduplicar eventos, processar fora da requisição e reconciliar com o estado atual do provedor. Tratar eventos fora de ordem, concorrência, falhas de pagamento, cancelamento e mudança de plano. Não ativar plano a partir do redirect do browser. A API é a autoridade dos direitos de uso efetivos; a fonte financeira externa continua sendo o provedor.

## Administração e atualização das bibliotecas

Entregar endpoints administrativos para contas, papéis, planos, configurações, consumo, filas, falhas, catálogo de provedores/modelos, releases e auditoria. O Django admin pode apoiar operações, mas não substitui o contrato do painel web do produto.

Não conceder leitura automática de conteúdo privado a todo operador. Se suporte precisar acessar conteúdo, usar concessão específica do workspace, temporária e auditada. Restrinja as operações administrativas ao papel autorizado e registre as alterações na auditoria.

Implemente a atualização como promoção de runtime release: combinação imutável de commits/versões de Chatlens, Genflow, R e dependências, com digest e schema suportado. Registrar release disponível, validação, testes, aprovação operacional, implantação, saúde e rollback.

O botão de atualização dispara uma operação assíncrona limitada a fontes confiáveis configuradas no servidor. Um executor separado da API constrói e verifica uma biblioteca R privada nova. A promoção muda a versão usada por novos jobs; cada job existente mantém sua release. Confirmar versões realmente carregadas e preflight de assinaturas em processo R novo. Rollback deve considerar compatibilidade de banco e cache, sem apagar resultados históricos. A operação usa processos locais e pode ser supervisionada por systemd.

Não aceitar URL Git arbitrária, comando shell ou instalação de pacote pela API. Não conceder acesso irrestrito ao host ao processo web. Se o executor não estiver configurado, expor indisponibilidade real e instruções de configuração, sem retornar sucesso fictício.

## Contrato HTTP compartilhado

Publique OpenAPI em `/api/v1/openapi.json`, schemas versionados e exemplos sintéticos para gerar o cliente TypeScript. Documente autenticação/CSRF, paginação por cursor, filtros, ações por papel, limites de upload e erros.

Famílias mínimas: `auth`, `me`, `workspaces`, `contacts`, `conversations`, `uploads`, `imports`, `messages`, `attachments`, `processing-quotes`, `processing-runs`, `prompts` e suas versões, `analysis-quotes`, `analysis-runs`, `jobs`, `analyses`, `timeline`, `exports`, `billing`, `capabilities` e `admin`. Use as rotas propostas no documento compartilhado quando disponível. Defina exclusão, sessões e concessões MCP explicitamente no OpenAPI.

Operações longas retornam `202` com `job_id` e ID do recurso de domínio. Erros seguem `{error: {code, message, details, request_id}}`. IDs são opacos, datas ISO 8601, dinheiro em unidade mínima inteira com moeda. `/me` retorna workspaces, papéis e permissões efetivas; `/capabilities` retorna recursos/modelos habilitados e motivos de indisponibilidade.

Exigir `Idempotency-Key` para submissões e operações de custo, vinculada ao ator/workspace/rota e hash do payload. Repetir chave/payload retorna o recurso existente; payload diferente retorna `409`. Persistir a chave junto da criação para suportar timeout HTTP e retry do frontend. Definir TTL e comportamento após expiração. Suportar polling com backoff; SSE é opcional e não é fonte de verdade.

O frontend nunca acessa R, banco, secrets ou filesystem diretamente e nunca decide preço, autorização ou conclusão de job. CORS restrito e sessão na mesma origem por padrão.

## MCP posterior

Prepare serviços de consulta reutilizáveis. Após o núcleo, implementar MCP remoto de leitura com SDK mantido, HTTPS, OAuth, scopes e concessões revogáveis por conversa/workspace. Ferramentas: `list_conversations`, `search_messages`, `get_message_context`, `get_analysis`, `get_timeline`; limites e paginação obrigatórios. Acrescentar `search`/`fetch` conforme o cliente exigir.

Cada chamada passa pela autorização corrente da API. Tokens têm audiência adequada; não repassar token de um serviço para outro como identidade. Não incluir billing, deploy, deleção ou execução paga no conjunto inicial. Confirme compatibilidade real com ChatGPT e Claude nas documentações oficiais vigentes. MCP não converte assinatura de um aplicativo em crédito para as APIs da plataforma.

## Critérios de aceite

1. Dois usuários importam ZIPs com o mesmo nome; nenhum objeto, resultado, busca, cache, URL ou erro permite acesso cruzado.
2. Uma conversa mantém duas importações e suas análises, sem substituir originais nem contar períodos sobrepostos duas vezes.
3. Dois arquivos de áudio diferentes com o mesmo basename recebem resultados corretos; mudar modelo preserva a proveniência e a versão anterior.
4. Importação e aliases funcionam com mais de 40 participantes; nomes especiais e ZIPs hostis não escapam do sandbox.
5. Reiniciar API/supervisor/R em pontos de falha controlados recupera etapas concluídas e checkpoints compatíveis. Worker antigo não publica após perder lease.
6. Testar interrupções antes/depois da chamada ao provedor, do checkpoint, do upload do artefato e do commit no banco, incluindo resultado externo desconhecido.
7. Repetir requisição, retry, `force`, webhook e cancelamento não duplica cobrança interna. Reservas concorrentes não excedem saldo/teto.
8. Análise suporta múltiplos prompts/períodos; limita contexto; mantém input imutável; valida evidências e apresenta cobertura parcial.
9. Admin promove release testada com job antigo em andamento, confirma namespace novo e executa rollback compatível.
10. Exclusão impede leitura e republicação; restauração de backup não ressuscita conteúdo excluído.
11. Fluxo completo funciona com fixtures sintéticas e provedores simulados; testes pagos são separados, limitados e opt-in.
12. OpenAPI, cliente/fixtures compartilháveis, migrações, scripts locais sem Docker, health/readiness, métricas, runbooks e matriz de permissões estão entregues.

Implemente primeiro uma fatia completa cadastro → importação → job recuperável → consulta; depois complete mídias/análises, billing e administração. O escopo comercial só está concluído quando os critérios correspondentes passam. Deixe fusão automática, MCP público e sentimento/acústica claramente classificados como evolução, sem prometer telas funcionais para capacidades inexistentes.
