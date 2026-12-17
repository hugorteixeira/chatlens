# Prompt para construir o frontend do Chatlens

Desenvolva o frontend de um SaaS chamado Chatlens. O produto organiza exportações de conversas do WhatsApp, transcreve áudios, descreve imagens e permite executar diferentes análises com prompts prontos ou personalizados. Uso pessoal e profissional têm a mesma prioridade: conversas com clientes, amigos, parceiros e família.

Quero uma aplicação funcional com cadastro, área do cliente, configurações, múltiplas conversas/importações, processamento em segundo plano, biblioteca de prompts, análises com evidências, billing e painel administrativo com atualização de releases das bibliotecas. A experiência deve ser simples mesmo quando o processamento demora ou parte dos arquivos falha.

O backend é `chatlens_api`, uma API Django/DRF com PostgreSQL e workers R executando `chatlens` e `genflow`. A API é a autoridade de autenticação, permissões, estado, consumo, cobrança e configurações. O frontend não chama funções R ou provedores LLM diretamente.

Use React, TypeScript e Vite. Utilize roteamento, cliente de consultas com cache e invalidação, formulários validados e componentes acessíveis. Fixe versões de dependências. Prefira sessão em cookie HttpOnly/Secure e CSRF, com frontend e `/api/v1` sob a mesma origem; siga o mecanismo efetivamente documentado pelo backend.

## Contrato antes das telas

Leia o OpenAPI do backend em `/api/v1/openapi.json` ou no arquivo fornecido. Leia `01-arquitetura-e-contrato.md` e o prompt do backend quando disponíveis. Gere ou valide tipos e cliente HTTP contra o contrato. Documente qualquer divergência; não invente outra API só para fazer as telas funcionarem.

Se o backend ainda não existir, implemente um adaptador tipado e fixtures sintéticas compatíveis com o contrato proposto, usando mocks de rede em modo de demonstração explícito. O modo real não pode cair automaticamente em mocks quando o servidor falha. Entregue a lista exata de endpoints/campos pendentes e os testes que precisarão rodar contra a API real.

Entidades comuns: usuário autentica; workspace possui dados e assinatura; contato é uma pessoa/cliente opcionalmente cadastrado, sem receber acesso; conversa lógica contém várias importações; importação representa um ZIP; snapshot é a versão imutável de mensagens/enriquecimentos usada numa análise. Prompts têm versões; análise tem itens por prompt/período; job representa execução em segundo plano. Não tratar esses conceitos como uma única tela de arquivos.

Famílias de API: `auth`, `me`, `workspaces`, `contacts`, `conversations`, `uploads`, `imports`, `messages`, `attachments`, `processing-quotes`, `processing-runs`, `prompts`/versões, `analysis-quotes`, `analysis-runs`, `jobs`, `analyses`, `timeline`, `exports`, `billing`, `capabilities` e `admin`.

IDs são opacos; listagens usam cursor; datas ISO 8601; dinheiro em unidade mínima inteira e moeda. Erros seguem `{error: {code, message, details, request_id}}`. Operações longas retornam `202`, `job_id` e o recurso de domínio. `/me` informa workspaces, papéis e permissões; `/capabilities` informa funcionalidades/modelos disponíveis e motivos de indisponibilidade.

Estados de job exatos: `queued`, `running`, `retry_wait`, `cancel_requested`, `cancelled`, `succeeded`, `partially_succeeded`, `failed`, `needs_review`. Traduza-os para rótulos claros e derive ações das permissões/capacidades retornadas pela API.

## Direção da experiência

Interface em português do Brasil, preparada para tradução e fusos. Visual discreto, legível e adequado a conversas privadas. Layout responsivo, navegação por teclado, foco visível, contraste adequado e estados acessíveis a leitores de tela. Tabelas e gráficos precisam continuar úteis em celular.

Navegação principal: Início, Conversas, Pessoas e clientes, Prompts, Análises, Atividades, Consumo e plano, Configurações. Integrações aparece quando houver capacidade real. Administração tem área própria e só aparece para quem possui permissão.

Uma pessoa com apenas um workspace não deve enfrentar um seletor desnecessário no onboarding. Se houver vários, tornar o workspace ativo evidente e permitir troca segura. Coleções pessoais/profissionais são organizacionais; não equivalem automaticamente a grupos de acesso.

Priorize o fluxo importar → conferir → processar → analisar → conferir evidências. Nomes como `RDS`, `cache_dir`, leases e quantidade de workers ficam fora das telas comuns. Provedor/modelo, cobertura e custo aparecem onde ajudam a pessoa a decidir. Detalhes de runtime pertencem à administração.

## Cadastro e configurações

Implementar cadastro, verificação de e-mail, login, recuperação de senha, logout e sessões conforme API. Onboarding curto: pessoal, profissional ou ambos; fuso/idioma; primeira importação. As duas coleções de prompts recebem o mesmo destaque e a finalidade pode mudar depois.

Configurações do cliente: perfil, e-mail, segurança/sessões, fuso, idioma, preferências de processamento, pseudônimos, retenção, limites de gasto e gestão de dados. Quando membros estiverem habilitados, mostrar convites/papéis conforme permissão. Não criar um sistema de autorização em estado local.

Apresentar pseudonimização como substituição de nomes. Não prometer anonimização integral de textos, voz ou imagens. Mostrar quais dados serão enviados ao provedor antes de iniciar processamento pago. A escolha de analisar textos com pseudônimos não significa que os áudios originais foram anonimizados.

## Início e organização das conversas

Início resume conversas organizadas, importações recentes, trabalhos em andamento, análises recentes e consumo do período. Todos os números vêm da API. Tela vazia orienta a primeira importação; não simule estatísticas para preencher cards.

Pessoas e clientes é um cadastro simples opcional com nome, tipo/etiquetas, observações e conversas relacionadas. Deixe claro que cadastrar um contato não cria login nem convida a pessoa. Não transformar a primeira versão num CRM completo.

Lista de conversas com pesquisa, etiquetas, finalidade, participantes, período coberto, última importação, cobertura de mídias e status. Suportar criação, renomeação, arquivamento e exclusão conforme contrato. Nome do contato ou arquivo não deve ser usado como ID.

Detalhe da conversa organiza visão geral, mensagens, importações, mídias e análises. Mostre o snapshot ativo da visualização e permita selecionar outro. Uma importação nova não deve fazer a análise antiga parecer baseada nos novos dados.

## Importação de múltiplos arquivos

Permitir arrastar ou selecionar vários ZIPs, cada um com progresso de upload, validação e resultado próprio. A pessoa escolhe conversa existente ou nova por arquivo. Mostrar limites de tamanho/tipo antes do upload e erros acionáveis depois.

Suporte anunciado é exportação Android compatível com o backend. Não sugerir conexão automática à conta WhatsApp, importação iOS, leitura de PDF/vídeo ou sincronização contínua se a API não oferecer isso.

Após importar, mostrar resumo verificável: período, fuso e formato de data, participantes, mensagens, áudios/imagens presentes, ausentes, omitidos e anexos sem processamento. Se houver ambiguidade entre arquivos de conversa, exibir resolução requerida pela API.

ZIP repetido apresenta o registro existente e a ação permitida pelo servidor. Exportações sobrepostas ficam identificadas. No MVP, escolha um snapshot por análise; não somar ou fundir mensagens no browser. Histórico de importações preserva arquivos, datas, cobertura, opções de parsing e snapshots.

Permitir selecionar mídias/opções suportadas e consultar `processing-quotes`. Exibir o que será reutilizado, o que será processado, estimativa de gasto, teto e destino dos dados. Ao confirmar, criar o trabalho e permitir sair da tela. A tela diferencia upload concluído, importação concluída e mídias processadas.

## Leitor de mensagens e mídias

Usar paginação e virtualização para conversas extensas. Filtros por período, participante, tipo de mensagem e busca; preservar posição ao abrir evidência e voltar. Não baixar o histórico inteiro só para pesquisar no cliente.

Mensagens distinguem texto original, transcrição e descrição de imagem. Previews ou playback de mídia só aparecem com acesso autorizado. URLs temporárias podem expirar; solicitar nova autorização de download quando necessário. Renderize Markdown/HTML não confiável de forma sanitizada.

Para cada mídia, mostrar processada, reutilizada, ausente, falha ou pendente. Um resultado antigo ainda válido não deve parecer apagado porque uma tentativa nova falhou. Versões de descrições ficam consultáveis quando a API fornecer o histórico; transcrições seguem o contrato efetivamente implementado.

Traduzir políticas de imagem: `missing` como completar imagens sem descrição, `configuration` como completar para o prompt/modelo escolhido e `force` como gerar uma nova versão de todas as selecionadas. Explicar custo e preservar versões anteriores. Não aplicar esses controles a áudio se o backend não tiver capacidade equivalente.

## Prompts e criação de análises

Biblioteca com coleções pessoal e profissional, busca, favoritos, duplicação, edição de cópia privada, arquivamento e histórico de versões. Modelos pessoais: temas recorrentes, dinâmica de comunicação e desacordos/reparação. Modelos profissionais: dúvidas, objeções, compromissos e pedidos pendentes. Usar exemplos sintéticos.

Editor permite instruções em linguagem natural, nome, finalidade e formato esperado suportado. Prompts de imagem são distintos dos prompts de análise. Alterar um prompt cria versão e não muda resultados existentes. Não oferecer programação, comandos ou ferramentas privilegiadas ao usuário.

Fluxo de análise: selecionar conversa e snapshot, intervalo/períodos, um ou vários prompts, perfil de modelo e opções permitidas. Períodos aceitos: `all`, `year`, `month`, `week`, `day`; formatos: `simple`, `raw`. Apresente isso como escolhas compreensíveis, com padrões adequados e opções avançadas recolhidas.

Consultar `analysis-quotes` e mostrar quantidade de análises, cobertura disponível, mídias ainda incompletas, estimativa/teto e saldo. Alterações de escopo invalidam a cotação. Não calcular preço final no navegador. Confirmar execução usa cotação válida e chave de idempotência persistida para a tentativa da interface.

Permitir executar vários prompts sobre o mesmo material sem sugerir nova transcrição automática. Mudança de modelo ou prompt mostra consequências reais retornadas pela API. Orçamento de contexto e divisão em blocos são responsabilidades do backend; a UI apresenta cobertura e limitações.

## Atividades e retomada

Central de atividades lista trabalhos de todas as conversas autorizadas com tipo, etapa, progresso real, tentativas, horário e ação disponível. Após refresh, logout/login ou reinício do navegador, reconstrua o estado consultando a API.

Use polling com backoff e tratamento de aba inativa; SSE somente se houver suporte documentado. Queda de conexão apresenta “reconectando” e a hora da última informação. O browser desconectado não significa que o job falhou. Não animar progresso inventado ou marcar sucesso antes do backend.

Apresentar itens concluídos, reutilizados, ausentes e falhos, com erro legível e referência de suporte. “Resultado parcial” deve ser distinto de “Concluído”. `needs_review` explica o motivo informado pela API, inclusive resultado/custo ainda não confirmado. Nunca iniciar retry pago automaticamente pelo frontend.

Cancelar mostra solicitação pendente até confirmação. Retry solicita apenas o que o backend considera elegível e usa idempotência. Diferenciar “retomar esta execução” de “gerar novas versões”. Preservar resultados já disponíveis.

## Resultados e evidências

Leitor de análise com resumo, observações, hipóteses, sugestões, cobertura, limitações e fontes. Mostrar snapshot, período, versão do prompt e modelo usados. Metadados técnicos extensos podem ficar em detalhes.

Clicar em uma evidência abre a mensagem e sua vizinhança autorizada, com remetente/data e indicação de mídia. Não transformar texto arbitrário do modelo em link de evidência; usar referências validadas pela API. Uma citação inválida ou não localizada deve aparecer como tal.

Permitir comparar duas análises escolhidas, mantendo visível o que mudou: prompt, modelo, período ou snapshot. Não apresentar diferenças de resultado como mudança de comportamento quando a fonte ou método também mudou.

Timeline inicial mostra métricas calculadas pelo backend, como volume diário e distribuição por participante. Gráficos incluem rótulos, legenda, explicação do recorte e tabela alternativa. Datas sem observações são ausência de dados. Filtro de gráfico e lista de evidências devem concordar.

Sentimento diário e emoção vocal são evolução: só aparecem com capacidade implementada, método, cobertura e incerteza retornados pela API. Não invente escores emocionais para uma demonstração que pareça real. Não apresentar diagnóstico, certeza de intenção ou nota global da qualidade do relacionamento.

Exportação usa job/endpoint autorizado e formatos que a API realmente produzir. Não expor paths RDS ou compartilhar análise publicamente por padrão.

## Consumo e billing

Tela com plano, limites, saldo disponível/reservado/consumido, estimativas pendentes, histórico por job e unidades de áudio/imagem/texto/armazenamento. Se houver créditos, mostrar como as unidades foram convertidas e qual regra foi aplicada.

Integrar checkout e portal hospedados do provedor via URLs emitidas pela API. Nenhum segredo ou dado de cartão deve ficar no frontend. Após retorno, consultar o estado canônico até reconciliar; redirect bem-sucedido sozinho não significa pagamento confirmado.

Mostrar upgrade/downgrade, renovação, cancelamento, faturas e falha de pagamento conforme capacidades e regras do backend. Limites atingidos devem explicar alternativas disponíveis. Cancelar assinatura e excluir dados são ações diferentes. Não recalcular permissões de plano no cliente.

## Painel administrativo

Área separada para contas de clientes do SaaS, workspaces, planos, configurações globais, consumo, armazenamento, jobs, incidentes, provedores/modelos, auditoria e runtime releases. Distinguir essas contas dos contatos cadastrados dentro de uma conversa.

Listagens operacionais não mostram conteúdo privado de chats. Acesso de suporte, se suportado, exige concessão válida e deve tornar seu escopo/prazo visíveis. Proteção real continua no backend, mesmo quando botões e rotas são ocultados.

Na área de bibliotecas, mostrar releases disponíveis, versões de Chatlens/Genflow/R, verificação de compatibilidade, release ativa e efetivamente carregada pelos workers, jobs afetados e histórico de deploy. Operador seleciona release permitida e solicita validação/promoção; status vem de um job de deploy.

Oferecer confirmação contextual para promoção/rollback com impacto informado pela API. Mostrar drenagem, inicialização e saúde dos workers quando disponíveis. Não disponibilizar terminal, URL de repositório arbitrária ou instalação direta em processo R ativo. Sem executor configurado, mostrar a indisponibilidade real.

## Integrações futuras

Preparar tela condicional para MCP com conexão, conversas autorizadas, scopes, expiração, último acesso e revogação. Só ativar quando o backend oferecer integração real e verificada com o cliente externo.

Explicar que ChatGPT/Claude receberá os trechos autorizados e usará o modelo disponível no aplicativo externo. Não anunciar modelo mais forte automaticamente, uso ilimitado ou conversão de assinatura externa em créditos da API do Chatlens. Ferramentas MCP iniciais são de leitura.

## Estados da interface e validação

Todas as telas precisam de loading, vazio, erro, permissão insuficiente e sucesso conforme o caso. Diferenciar `401`, `403`, `409`, validação, limite de uso e indisponibilidade. Preservar formulários em falha recuperável e nunca repetir ação de custo sem a chave original de idempotência.

Inclua workspace, snapshot e filtros nas chaves do cache. Ao trocar de workspace ou sair, cancelar consultas antigas e limpar dados sensíveis para evitar exibição cruzada por respostas atrasadas. Não guardar tokens, chats, transcrições ou resultados completos em localStorage nem em analytics/session replay. Estado de navegação não sensível pode ser persistido com escopo.

Exclusão de conversa/conta mostra o alcance e acompanha conclusão no backend. Pedidos de exportação e retenção têm estados reais. Exclusão financeira e exclusão de conteúdo seguem ações distintas definidas pela API.

Teste fluxos, não apenas snapshots visuais: cadastro, importações múltiplas, ZIP repetido, erro parcial de mídia, dois prompts, evidência, recuperação após refresh, rede interrompida, cancelamento, retry idempotente, billing pendente e promoção de release com falha. Testar viewport móvel, teclado e leitor de tela nos fluxos principais.

Teste tentativa de acessar IDs de outro workspace, troca de workspace com consultas em andamento, Markdown malicioso, sessão expirada, URL de mídia expirada e atualização de permissões. Mocks devem cobrir esses casos sem se passar por validação do backend. Execute pelo menos um fluxo completo contra a API real com dados sintéticos antes de declarar a integração pronta.

Entregue aplicação, cliente tipado, fixtures, testes, build validado, configuração documentada e mapa telas/endpoints. A entrega deve declarar quais funcionalidades usam API real e quais permanecem demonstrativas ou indisponíveis. Complete a experiência do MVP com os dois públicos, billing e administração; recursos futuros não devem virar botões sem funcionamento.
