# Chatlens SaaS

Aplicação local em Linux, sem Docker: Django/DRF, PostgreSQL, processos R isolados e React/TypeScript. O pacote R continua na raiz; o SaaS está inteiramente em `saas/`. Uso pessoal e profissional compartilham as mesmas funcionalidades.

## Começar nesta máquina

A instalação e a jornada de cadastro → importação → análise → evidências → consumo foram exercitadas com arquivos sintéticos. O launcher (`./run-app.sh`) usa exclusivamente as portas **55439** (PostgreSQL), **8094** (API) e **5187** (frontend); não usa `DATABASE_URL` de outros projetos.

Para subir PostgreSQL, API, workers e frontend e abrir automaticamente no Chromium (executando o setup inicial se ainda não tiver sido feito):

```bash
./run-app.sh
```

Para testar sem chaves de IA (com respostas sintéticas):

```bash
./run-app.sh --fixture
```

Abra **http://127.0.0.1:5187** (aberto automaticamente no Chromium), crie sua conta e confirme o e-mail. No desenvolvimento, as mensagens ficam em `saas/.data/mail/`; para consultar a última mensagem local:

```bash
./run-app.sh mail
```

`--fixture` usa respostas de IA **sintéticas e identificadas**. Uploads, parser R, snapshots, filas, citações, carteira e persistência são reais. Não faça inferências sobre uma conversa usando as respostas de teste.

Cadastro local em `--fixture` usa um contador separado de até 100 tentativas por minuto em loopback, para os testes do navegador não consumirem a cota do modo live. Fora dessa condição, permanecem 8 tentativas por hora. Respostas 429 informam o tempo restante real da janela, sem reiniciar a espera a cada tentativa.

```bash
./run-app.sh status        # consulta o status dos processos
./run-app.sh logs          # acompanha logs da API, frontend e workers
./run-app.sh --app         # abre o Chromium em janela dedicada (--app)
./run-app.sh --fg          # acompanha logs no terminal e encerra tudo com Ctrl+C
./run-app.sh restart       # reinicia os serviços e abre no Chromium
./run-app.sh stop          # encerra API, workers e frontend
```

`stop` encerra somente os processos registrados pelo launcher; mantém PostgreSQL e os dados. Iniciar novamente reutiliza os dados. Jobs interrompidos são recuperados quando a lease vence. O launcher de desenvolvimento não substitui um gerenciador de serviços.

Para conceder acesso administrativo à sua conta já cadastrada:

```bash
./run-app.sh admin --email seu-email@example.com
```

Entre com e-mail e senha ou atualize a página se já estiver conectado. O menu **Administração** fica disponível assim que a conta recebe o papel de administrador. As permissões de cada workspace continuam valendo para o acesso às conversas.

Em **Configurações → Conta e segurança**, o administrador pode confirmar o próprio e-mail ao lado do status do endereço. Em **Seus dados e acessos**, qualquer pessoa pode exportar seus dados, encerrar outras sessões, solicitar a redefinição da senha ou excluir a conta. Para confirmar o e-mail como administrador, encerrar as outras sessões ou excluir a conta, informe a senha atual.

## Instalação em outro Linux

Pré-requisitos: R e compiladores necessários às dependências, Python 3.12–3.14, `uv`, Node compatível com Vite 8, npm, PostgreSQL com `initdb`/`pg_ctl`/`psql`/`pg_dump`/`pg_restore` no PATH, FFmpeg e ffprobe. O ambiente verificado usou R 4.6.1, Python 3.14.7, PostgreSQL 18.6 e Node 26.10.0. As dependências Python/JS têm lockfiles.

O Genflow precisa estar instalado ou disponível em um checkout confiável. Se necessário, copie `.env.example` para `.env` e configure `GENFLOW_BUILD_SOURCE=/caminho/absoluto/genflow`. O setup instala os Imports desse checkout, fixa uma cópia de Genflow e suas dependências na biblioteca R privada e instala Chatlens. Não faz clone ou atualização silenciosa de repositórios.

O PostgreSQL criado pelo launcher usa `trust` **somente em loopback para desenvolvimento pessoal**. Uma instalação compartilhada precisa de usuário/senha próprios e controle de acesso. O launcher recusa URLs fora do banco local dedicado; use os comandos manuais abaixo para outro ambiente.

A configuração `.env` é lida pelo launcher sem executar comandos shell. Proteja o arquivo com `chmod 600 saas/.env`. Os management commands executados diretamente recebem configuração do ambiente do processo; eles não carregam `.env` automaticamente.

## Aparência e preparo de mídias

Em **Configurações → Aparência**, escolha Floresta (padrão), Oceano ou Violeta. As barras de rolagem seguem a paleta ativa. No Chromium, o indicador de 32 × 4 px se move sobre um trilho transparente e preserva a área de arraste do navegador. Em navegadores sem suporte à personalização do indicador, a barra fina mantém o comprimento nativo. O modo de cores forçadas mantém as barras do sistema. O navegador guarda a preferência por conta e a aplica nos workspaces dessa conta. Em navegadores com armazenamento local bloqueado, a escolha vale durante a sessão.

Em **Preparar mídias**, busque os modelos disponíveis pelo nome, ID ou serviço. Use as setas e Enter para escolher ou Esc para fechar o menu sem alterar a seleção. **Reprocessar mídias já concluídas** começa desmarcado. Marcar essa opção gera novas versões com cobrança adicional após a confirmação. Desmarcar tanto áudios quanto imagens limpa a opção.

As paletas, os estilos comuns e o seletor de tema ficam em `web/src/theme/`. O catálogo administrativo e os campos de modelo de transcrição, imagem e análise compartilham o componente `web/src/ui/ComboBox.tsx`.

## Modelos e serviços

Abra **Administração → Modelos e serviços**. O catálogo usa a biblioteca R da versão ativa em **Bibliotecas**. A transcrição com Gemini e OpenRouter requer o Genflow 0.0.52 ou posterior. O Genflow 0.0.54 unifica as tags de modelos locais, externos e personalizados. A versão 0.0.53 oferece tags apenas para OpenAI. Para atualizar, prepare uma versão com `GENFLOW_BUILD_SOURCE` e promova-a em **Bibliotecas**.

Com Genflow 0.0.55, **Explorar catálogo** reúne as listas salvas dos serviços locais e externos. Filtre por serviço, capacidade ou nome. A linha sob as tags indica as operações integradas ao Genflow. Uma capacidade declarada pelo provedor pode ainda não ter integração. Para atualizar uma lista, escolha o serviço no explorador e use o botão de atualização. **Voltar ao cadastro** mostra os usos aceitos pelo Chatlens.

O Genflow reúne as capacidades de cada modelo pelo serviço e pelo ID. Trocar o uso filtra as opções e mantém as tags na mesma ordem. A busca aceita o nome do modelo ou uma funcionalidade. A atualização traduz métodos, categorias, modalidades de entrada e saída e esquemas de cada serviço para as tags comuns. Decisão identifica escolhas estruturadas e raciocínio indica suporte ao processo de raciocínio do modelo. O Ollama consulta detalhes de cada modelo com `/api/show`. O llama.cpp usa as modalidades publicadas na lista do servidor. Sem confirmação, um nome de arquivo de modelo local não garante visão.

Na OpenAI, a lista da conta informa os IDs disponíveis. Por exemplo, `gpt-6.2-sol` tem as tags **Texto**, **Visão** e **Raciocínio**. A descrição de imagens exige leitura de imagem com saída em texto. Gerar imagens, sintetizar voz e transcrever áudio são capacidades distintas. O aviso **Visão a confirmar** indica que a entrada de imagem ainda não foi verificada para aquele ID. Modelos com incompatibilidade conhecida ficam fora da lista e não podem ser cadastrados manualmente para esse uso.

1. Escolha o **Uso** e o **Serviço**. O Genflow informa os serviços locais, externos e personalizados que atendem a cada uso. A descrição de imagens envia uma imagem a um modelo de texto com visão. Nos catálogos sem informação detalhada de compatibilidade, confira os modelos marcados como “Visão a confirmar”.
2. Confira as credenciais indicadas. A API e os workers leem o `~/.Renviron` da conta do servidor, com suporte a `CHATLENS_RENVIRON` ou `R_ENVIRON_USER` para indicar outro arquivo. A última atribuição literal de cada variável no arquivo prevalece sobre o ambiente do processo. O leitor aceita aspas e `export` e não executa os comandos do arquivo. Após uma alteração, use **Reler credenciais**. Para alterações no ambiente do processo, reinicie o serviço. O navegador recebe os nomes das variáveis e sua origem. Somente as variáveis do serviço selecionado são repassadas ao processo R da tarefa.
3. A abertura do menu lê os catálogos existentes. Em modo real, **Atualizar lista** consulta apenas o serviço selecionado. **Atualizar externas** ou **Atualizar locais** permite revisar e atualizar os serviços elegíveis para o mesmo uso no grupo selecionado. Cada serviço atualiza seu catálogo completo pelo Genflow. Uma falha mantém a lista anterior. A atualização não envia conversas nem gera conteúdo.
4. Busque e selecione o **Modelo**. Quando o serviço aceita IDs fora da lista, a opção manual aparece ao lado do campo. Defina o nome e os créditos por 4.000 bytes de texto, imagem ou minuto de áudio. O limite de entrada em bytes vale para análise. Clique em **Cadastrar modelo**. A atualização das listas preserva os cadastros, preços e estados de ativação.
5. Ative ou desative cada modelo na seção **Modelos cadastrados**. A ausência de uma credencial obrigatória bloqueia o uso. A presença da credencial indica configuração local. O acesso ao modelo remoto depende da conta no provedor.

Para **Transcrição de áudio**, selecione **Gemini** (`GOOGLE_API_KEY` ou `GEMINI_API_KEY`) e procure `gemini-transcribe-1` ou `gemini-3.5-transcribe`. Em **OpenRouter** (`OPENROUTER_API_KEY`), procure por exemplo `google/gemini-3.5-transcribe`. Os IDs variam por serviço. O menu exibe modelos compatíveis com envio de arquivos e exclui os exclusivos de transmissão ao vivo ou processamento em lote. O worker divide gravações longas no Gemini em trechos de até 14 minutos para respeitar o limite de identificação de falantes.

O padrão é o diretório compartilhado do Genflow, `tools::R_user_dir("agent_models", "data")`. Defina `CHATLENS_GENFLOW_MODELS_DIR` para usar um catálogo isolado. API e workers precisam usar o mesmo diretório e configuração do Genflow. O modo `--fixture` permite consultar as listas e usa somente respostas sintéticas.

## Testes reais de IA

Inicie com `./run-app.sh --live`. Importe um ZIP pequeno do WhatsApp Android, confira o TXT, o fuso, a ordem das datas e os anexos. Experimente uma imagem, um áudio curto e uma análise usando modelos cadastrados. Revise a cotação antes de iniciar cada geração, pois ela pode consumir créditos do provedor.

## Produto e limites explícitos

- Cadastro, verificação de e-mail, login com senha, logout, recuperação de senha, encerramento de outras sessões, workspaces com owner/member/viewer e contatos distintos das contas SaaS.
- Múltiplos ZIPs, revisão de candidatos TXT, snapshots imutáveis, downloads privados, busca, leitura de mensagens, contagem diária e participação por remetente.
- Áudio, imagens, pseudônimos, versões de mídia e reprocessamento explícito. Pseudônimos não tornam voz, imagens ou todo o conteúdo anônimos.
- Prompts pessoais/profissionais/personalizados, tipos análise/imagem, duplicação, arquivamento e versões. Análises fixam snapshot, prompt, perfil e runtime.
- Divisão de entrada por bytes UTF-8, sem descartar mensagens. Síntese opcional em árvore; se uma resposta exceder o orçamento da próxima etapa, as partes ficam disponíveis e a síntese é interrompida, sem truncamento silencioso. Bytes são um limite conservador, não tokens medidos.
- Referências validadas contra IDs do input; validade do ID não prova que a interpretação da IA está correta. O leitor permite conferir o contexto.
- ZIP: 200 MiB, até 10 mil entradas e 1 GiB expandido por padrão; originais por workspace: 2 GiB. Caminhos perigosos, links, entradas cifradas e compressão excessiva são rejeitados. O volume privado precisa de capacidade e monitoramento próprios para versões derivadas.
- Até 50 jobs pendentes por workspace, uma execução por workspace, duas globais. O launcher inicia dois supervisores. O limite de memória virtual por processo é de 4 GiB. A transcrição por `local-native` usa 16 GiB por padrão para acomodar o modelo e os mapeamentos da GPU. Ajuste esse limite em GiB com `CHATLENS_NATIVE_STT_ADDRESS_SPACE_GIB`. O limite respeita o teto do sistema e não reserva RAM. Os limites de CPU, duração e tamanho de arquivos continuam valendo.
- Análises até 200 partes iniciais, com até 199 etapas adicionais de síntese. O usuário pode recortar o período.
- Sem MCP público, sentimento diário, inferência de emoção vocal, integração direta com WhatsApp, importação iOS garantida ou fusão incremental. Não há vetores, broker, Redis ou serviços distribuídos extras.
- Armazenamento é um volume local privado. Não foi implementada uma instalação distribuída com S3; todos os workers usam a mesma montagem persistente.

## Billing

O preço ao cliente é fixado na cotação: imagem por arquivo; áudio por minuto arredondado; análise por blocos de 4.000 bytes. Sínteses são etapas adicionais com preço de contexto explicitado na cotação. A reserva é o teto autorizado; o ledger confirma etapas concluídas e libera o restante. Custos/tokens do provedor ficam **desconhecidos** quando o motor não os fornece normalizados.

Os planos iniciais são **exemplos para homologação**, R$ 39/2.000 créditos e R$ 119/8.000 créditos. Eles ficam indisponíveis até configuração de Stripe. Não representam preços comerciais recomendados. Crie novos planos por procedimento administrativo/migração para alterar os valores publicados; o painel associa IDs de preços com validação de moeda, valor e periodicidade mensal.

Para testar pagamentos: configure `STRIPE_SECRET_KEY=sk_test_...`, `STRIPE_WEBHOOK_SECRET`, preços recorrentes correspondentes, portal de cobrança e webhook em `/api/v1/webhooks/stripe`. Eventos importantes: `invoice.paid` e `customer.subscription.created/updated/deleted`. Configure a API de eventos do Stripe compatível com o SDK fixado no lockfile. Entregas são persistidas e reconciliadas pelo worker; o retorno do browser não concede créditos.

Roteiro sandbox: checkout, pagamento aprovado, evento duplicado, pagamento recusado, cancelamento, evento fora de ordem e nova fatura mensal. O teste automatizado usa assinaturas HMAC reais com segredo sintético e respostas Stripe controladas. **Pagamento externo completo ainda precisa ser homologado com sua conta Stripe.**

O checkout mantém uma chave de idempotência durável; uma resposta perdida reutiliza a mesma sessão. Um checkout pendente de outro plano deve expirar (até 31 minutos) antes de mudar a seleção.

## Jobs e falhas

Estados: `queued` → `running`; interrupção de lease → `retry_wait`; conclusão → `succeeded`; cobertura incompleta conhecida → `partially_succeeded`; cancelamento → `cancel_requested`/`cancelled`; falha conhecida → `failed`; chamada externa sem resultado confirmado → `needs_review`.

A claim usa PostgreSQL e fencing por tentativa; o processo HTTP nunca espera pela LLM. Cada tentativa tem diretório próprio. Checkpoints incluem hashes e identidade da etapa/runtime. Resultados completos são reaproveitados; uma chamada paga iniciada sem resultado confirmado não é repetida automaticamente. Uma tentativa antiga não publica snapshot ou débito.

Se a transcrição por `local-native` falhar antes de confirmar um resultado, o trabalho termina como **Falhou**. O Chatlens cobra apenas as etapas já confirmadas e libera o restante da reserva. A etapa interrompida não é repetida automaticamente. Serviços com endpoint de rede, inclusive `local-openai`, continuam sujeitos à revisão quando uma chamada paga fica sem confirmação.

`needs_review` mantém a reserva. Em **Administração → Trabalhos**, confira o provedor e registre o consumo confirmado e a justificativa. Não escolha valores por estimativa quando o resultado externo é desconhecido. As análises parciais permanecem acessíveis. Mídias parciais não são publicadas como snapshot completo. Os checkpoints ficam para diagnóstico e revisão.

Logs locais: `saas/.data/api.log`, `worker.log`, `worker-2.log`, `web.log`. Diagnósticos R completos ficam nos diretórios privados das tentativas, sem endpoint público. Eles podem conter trechos de conversa e não devem ser enviados a observabilidade pública.

## Atualizar Chatlens e Genflow

O setup não sobrescreve uma instalação do motor já existente. Em **Administração → Bibliotecas**, preparar release constrói o checkout confiável configurado, instala em outro diretório, executa `R CMD check` da Chatlens e testa o namespace carregado. Se `GENFLOW_BUILD_SOURCE` estiver definido, constrói também esse checkout; caso contrário, preserva o Genflow da release anterior.

A promoção só usa uma release pronta. Novos jobs usam a nova versão; jobs existentes preservam a release fixada. Promover uma release anterior faz rollback do motor. Código do frontend/API e migrações de banco têm atualização separada.

Em produção, o botão de build local fica desabilitado. O operador pode enfileirar uma construção em um executor confiável com:

```bash
saas/api/.venv/bin/python saas/api/manage.py stage_runtime --admin-email seu-email@example.com --workspace-id UUID
```

O worker precisa ter os checkouts e ferramentas de build configurados. Nada executa comandos, URLs Git ou pacotes fornecidos pelo navegador. A validação inclui a suíte da Chatlens e seu contrato com Genflow; não substitui a suíte completa do próprio Genflow. Não apague bibliotecas usadas por jobs históricos.

## Exclusão e backup/restauração

Excluir conversa oculta imediatamente, solicita cancelamento e remove originais/derivados quando os workers deixam de usá-los. A exclusão da conta exige a senha atual, cancela assinaturas e apaga os workspaces de sua propriedade para todos os membros. Outros workspaces dos quais a pessoa era apenas membro permanecem. Identificadores/registros financeiros necessários são preservados separadamente; dados da conta são substituídos por identificadores sem nome/e-mail original.

Uploads abandonados e cotações não utilizadas expiram. Exclusões são registradas também em `CHATLENS_DELETION_JOURNAL`, fora do banco. Em outro servidor, mantenha a cópia **mais recente** desse diário; um backup antigo sozinho não contém exclusões feitas depois dele. Backups, volume e diário precisam de criptografia e acesso restrito na infraestrutura. O app não afirma criptografia ponta a ponta ou criptografia própria do volume.

Backup é **offline**: pare API e todos os workers. O comando recusa jobs ativos; deixe uma tarefa terminar/cancelar antes da janela de backup. Nunca rode o backup enquanto processos continuam recebendo escritas.

```bash
./run-app.sh stop
saas/api/.venv/bin/python saas/api/manage.py backup --destination /caminho/privado/backup-novo --services-stopped
```

Restaure somente em um banco **vazio dedicado**. O comando valida hashes, não apaga tabelas existentes, aplica migrações e reaplica exclusões. RDS contém paths absolutos: restaure na mesma montagem e nos mesmos caminhos absolutos do manifesto. Guarde o segredo Django da instalação em separado em produção; a chave de desenvolvimento é incluída no backup local.

```bash
# CHATLENS_DATABASE_URL deve apontar explicitamente para o novo banco vazio.
saas/api/.venv/bin/python saas/api/manage.py restore_backup --source /caminho/backup --confirm-database nome_do_banco --services-stopped
```

`--database-only` é permitido quando **todos** os arquivos já estão nos paths originais e têm hashes idênticos. Usado na homologação de restauração em banco separado. Não existe remapeamento automático de paths. Uma política operacional sugerida é reter backups por 30 dias, com expiração real no storage; o script não apaga backups automaticamente.

**Exportação:** Configurações → Exportar meus dados gera NDJSON dos workspaces que você possui, mensagens, contatos, prompts e análises. Baixe ZIPs originais separadamente na aba Importações. Exportação por snapshot também está disponível.

## Operação sem Docker

Para um servidor, use PostgreSQL administrado pelo sistema, virtualenv, biblioteca R privada, frontend compilado e Gunicorn. Os exemplos em `ops/` não são instalados ou ativados automaticamente. Ajuste caminhos e variáveis ao host antes de usá-los.

```bash
npm run --prefix saas/web build
saas/api/.venv/bin/python saas/api/manage.py migrate --noinput
saas/api/.venv/bin/python saas/api/manage.py bootstrap
# Execute a partir de saas/api:
.venv/bin/gunicorn config.wsgi:application --bind 127.0.0.1:8094 --workers 2 --timeout 120
.venv/bin/python manage.py worker
```

Gunicorn serve o frontend compilado na mesma origem; Vite não é necessário nesse modo. Templates systemd: `ops/chatlens-api.service`, `ops/chatlens-worker@.service` (instâncias 1 e 2). `Restart=on-failure` reinicia processos, enquanto PostgreSQL e checkpoints permitem retomar trabalhos. O PostgreSQL deve estar iniciado por seu serviço próprio. Não execute o launcher e esses serviços nas mesmas portas ao mesmo tempo.

Produção: `CHATLENS_ENV=production`, segredo Django próprio, `PUBLIC_URL=https://...`, `ALLOWED_HOSTS` explícito, SMTP, usuário PostgreSQL dedicado, volume criptografado e TLS no proxy. Configure `CHATLENS_TRUST_PROXY=true` somente com o proxy sobrescrevendo headers e Gunicorn inacessível diretamente. `ops/nginx.conf.example` traz o bloco de encaminhamento e o limite de upload. `PROVIDER_MODE=fixture` é recusado em produção.

`/api/v1/health` verifica banco e informa runtime/worker; `/api/v1/capabilities` descreve recursos reais e motivos de indisponibilidade. O contrato está em `api/openapi.json` e `/api/v1/openapi.json`. Rotas privadas exigem sessão e escopo de workspace; mutações exigem CSRF. Imports/runs exigem `Idempotency-Key`. Chaves ficam persistidas enquanto os dados correspondentes existem; exclusão remove respostas idempotentes privadas.

## Verificação

```bash
./run-app.sh test
# Com o launcher ativo em --fixture e Chromium instalado:
npm run --prefix saas/web test:e2e
saas/api/.venv/bin/ruff check saas/api
npm run --prefix saas/web format:check
```

Os testes Python usam `test_chatlens` e storage temporário; nunca a pasta pessoal `~/.chatlens`. Os testes do browser criam contas/arquivos sintéticos no banco local e deixam screenshots/relatórios em diretórios ignorados. Credenciais usadas por E2E são exclusivamente sintéticas. O navegador verifica cadastro, importação real, análise, citações, créditos, contatos, prompts, troca de workspaces, ações da conta, acesso administrativo e acessibilidade no desktop e no celular.

Limitação de ambiente: validação comercial final ainda depende das suas chaves de IA, Stripe sandbox, SMTP real e domínio/TLS. Os templates systemd/proxy são fornecidos para instalação; não foram ativados como serviços da sua máquina. Não houve publicação, commit/push ou deploy remoto.
